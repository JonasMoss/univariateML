module

public import Asymptotics.Uniform.GammaModel
import all Asymptotics.Families.Gamma
import TauCeti.Probability.Distributions.Gamma.Pi
import Mathlib.Tactic

set_option linter.style.header false

/-! # Moments of the shape statistic of a gamma sample

For a sample of size `n ≥ 2` with shape `α` and scale `θ` let `W` be `logRatio`, let `r` be the
sample mean over the true mean and let `v = α / α̂`, where `α̂ = shape W` is the fitted shape.

* `map_ratio`: `r` has the gamma law with shape and rate `n α`.
* `indepFun_logRatio_ratio`: `W` and `r` are independent.
* `integral_logRatio`, `variance_logRatio`: `E W = k α - k (n α)` and
  `Var W = ψ'(α) / n - ψ'(n α)`.
* `integral_logRatio_sub_sq_le`: `E (α (W - k α))² ≤ 1 / n + 1 / n²`.
* `integral_inv_shape_sq_le`: **Lemma 2**, `E (α / α̂ - 1)² ≤ 4 (1 / n + 1 / n²)`.

This is Step 2 of `dev/research/uniform-wilks/gamma.md`.

## Deviations

None in Lemma 2. It holds for every `n ≥ 2` and every truth.
-/

public section

open Set MeasureTheory ProbabilityTheory TauCeti.Probability UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.GammaCorner

variable {n : ℕ}

/-- The sample mean over the true mean. -/
@[expose] noncomputable def ratio (p : Truth) (x : Fin n → ℝ) : ℝ := avg x / (p.1.1 * p.1.2)

@[fun_prop]
theorem measurable_ratio (p : Truth) : Measurable (ratio (n := n) p) := by
  unfold ratio avg
  fun_prop

@[fun_prop]
theorem measurable_logRatio : Measurable (logRatio (ι := Fin n)) := by
  unfold logRatio
  fun_prop

/-- The sample mean over the true mean is gamma with shape and rate `n α`. -/
theorem map_ratio (p : Truth) (hn : 0 < n) :
    (sampleLaw n p).map (ratio p) = gammaMeasure (n * p.1.1) (n * p.1.1) := by
  have hα := p.shape_pos
  have hθ := p.scale_pos
  have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h1 := map_sum_pi_gammaMeasure (ι := Fin n) (a := fun _ ↦ p.1.1) (fun _ ↦ hα)
    (inv_pos.mpr hθ)
  rw [Finset.sum_const, Finset.card_univ, nsmul_eq_mul, Fintype.card_fin] at h1
  have hc : 0 < p.1.2⁻¹ / (n * p.1.1) := by positivity
  have h2 := gammaMeasure_map_const_mul (a := n * p.1.1) (r := p.1.2⁻¹) hc
  rw [← h1, Measure.map_map (by fun_prop) (by fun_prop),
    div_div_cancel₀ (inv_pos.mpr hθ).ne'] at h2
  rw [← h2, sampleLaw]
  congr 1
  funext x
  simp only [ratio, avg, Function.comp_apply]
  field_simp

/-- `W` and the sample mean are independent. -/
theorem indepFun_logRatio_ratio (p : Truth) :
    IndepFun (logRatio (ι := Fin n)) (ratio p) (sampleLaw n p) := by
  have h := (indepFun_logRatio_mean (ι := Fin n) p.shape_pos (inv_pos.mpr p.scale_pos)).comp
    measurable_id (measurable_id.div_const (p.1.1 * p.1.2))
  refine h.congr (ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun x ↦ ?_)
  simp [ratio, avg]

theorem ratio_pos (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    0 < ratio p x :=
  div_pos (avg_pos hn hx) (mul_pos p.shape_pos p.scale_pos)

/-! ## Moments of the logarithm of a gamma variable -/

private theorem log_moments {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    MemLp Real.log 2 (gammaMeasure a r) ∧
      (∫ x, Real.log x ∂gammaMeasure a r) = digamma a - Real.log r ∧
      Var[Real.log; gammaMeasure a r] = deriv digamma a := by
  have hp : (a, r) ∈ domain := ⟨ha, hr⟩
  have he : Asymptotics.Gamma.directionStatistic (1, 0) = Real.log := by
    funext x
    simp [Asymptotics.Gamma.directionStatistic]
  obtain ⟨h1, h2, _⟩ := Asymptotics.Gamma.directional_partition_moments hp (1, 0)
  have h3 := Asymptotics.Gamma.directional_variance_eq hp (1, 0)
  rw [he] at h1 h2 h3
  refine ⟨h1, h2.symm.trans ?_, by simpa using h3⟩
  have h4 : HasDerivAt (fun t : ℝ ↦ Real.log (Real.Gamma (a + t)) - (a + t) * Real.log r)
      (digamma a - Real.log r) 0 := by
    have h5 := (hasDerivAt_id (0 : ℝ)).const_add a
    have h6 : HasDerivAt (Real.log ∘ Real.Gamma) (digamma a) (a + id (0 : ℝ)) := by
      simpa using hasDerivAt_logGamma ha
    exact ((h6.comp 0 h5).sub (h5.mul_const (Real.log r))).congr_deriv (by simp)
  have h7 : (fun t : ℝ ↦ Asymptotics.Gamma.logPartition ((a, r) + t • (1, 0))) =
      fun t : ℝ ↦ Real.log (Real.Gamma (a + t)) - (a + t) * Real.log r := by
    funext t
    simp [Asymptotics.Gamma.logPartition]
  rw [h7]
  exact h4.deriv

/-! ## Moments of `W` -/

private theorem scaled_sample (p : Truth) (i : Fin n) :
    (sampleLaw n p).map (fun x ↦ x i) = gammaMeasure p.1.1 p.1.2⁻¹ := by
  have := isProbabilityMeasure_gammaMeasure p.shape_pos (inv_pos.mpr p.scale_pos)
  exact (measurePreserving_eval (fun _ : Fin n ↦ gammaMeasure p.1.1 p.1.2⁻¹) i).map_eq

private theorem coord_moments (p : Truth) (i : Fin n) :
    MemLp (fun x ↦ Real.log (x i)) 2 (sampleLaw n p) ∧
      (∫ x, Real.log (x i) ∂sampleLaw n p) = digamma p.1.1 - Real.log p.1.2⁻¹ ∧
      Var[fun x ↦ Real.log (x i); sampleLaw n p] = deriv digamma p.1.1 := by
  obtain ⟨h1, h2, h3⟩ := log_moments p.shape_pos (inv_pos.mpr p.scale_pos)
  have hm := (measurable_pi_apply i).aemeasurable (μ := sampleLaw n p)
  rw [← scaled_sample p i] at h1 h2 h3
  refine ⟨(memLp_map_measure_iff h1.aestronglyMeasurable hm).mp h1, ?_, ?_⟩
  · rw [integral_map hm h1.aestronglyMeasurable] at h2
    exact h2
  · rw [variance_map (by fun_prop) hm] at h3
    exact h3

private theorem avgLog_moments (p : Truth) (hn : 0 < n) :
    MemLp (avgLog (n := n)) 2 (sampleLaw n p) ∧
      (∫ x, avgLog x ∂sampleLaw n p) = digamma p.1.1 - Real.log p.1.2⁻¹ ∧
      Var[avgLog (n := n); sampleLaw n p] = deriv digamma p.1.1 / n := by
  have hp := isProbabilityMeasure_gammaMeasure p.shape_pos (inv_pos.mpr p.scale_pos)
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he : (avgLog (n := n)) = fun x ↦ (n : ℝ)⁻¹ * ∑ i, Real.log (x i) := by
    funext x
    simp [avgLog, avg, div_eq_inv_mul]
  have hs : MemLp (fun x ↦ ∑ i, Real.log (x i)) 2 (sampleLaw n p) :=
    memLp_finsetSum _ fun i _ ↦ (coord_moments p i).1
  rw [he]
  refine ⟨hs.const_mul _, ?_, ?_⟩
  · rw [integral_const_mul, integral_finsetSum _ fun i _ ↦
      (coord_moments p i).1.integrable (by norm_num)]
    simp only [(coord_moments p _).2.1, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul]
    field_simp
  · rw [variance_const_mul]
    have hind : iIndepFun (fun (i : Fin n) (x : Fin n → ℝ) ↦ Real.log (x i)) (sampleLaw n p) :=
      iIndepFun_pi (μ := fun _ : Fin n ↦ gammaMeasure p.1.1 p.1.2⁻¹) (X := fun _ ↦ Real.log)
        fun _ ↦ Real.measurable_log.aemeasurable
    have hv := IndepFun.variance_sum (X := fun (i : Fin n) (x : Fin n → ℝ) ↦ Real.log (x i))
      (s := Finset.univ) (fun i _ ↦ (coord_moments p i).1)
      fun i _ j _ hij ↦ hind.indepFun hij
    have hf : (∑ i : Fin n, fun x : Fin n → ℝ ↦ Real.log (x i)) =
        fun x ↦ ∑ i, Real.log (x i) := by
      funext x
      simp
    rw [hf] at hv
    rw [hv]
    simp only [(coord_moments p _).2.2, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul]
    field_simp

private theorem logMean_moments (p : Truth) (hn : 0 < n) :
    MemLp (fun x ↦ Real.log (ratio p x)) 2 (sampleLaw n p) ∧
      (∫ x, Real.log (ratio p x) ∂sampleLaw n p) =
        digamma (n * p.1.1) - Real.log (n * p.1.1) ∧
      Var[fun x ↦ Real.log (ratio p x); sampleLaw n p] = deriv digamma (n * p.1.1) := by
  have hl : 0 < n * p.1.1 := mul_pos (by exact_mod_cast hn) p.shape_pos
  obtain ⟨h1, h2, h3⟩ := log_moments hl hl
  have hm := (measurable_ratio (n := n) p).aemeasurable (μ := sampleLaw n p)
  rw [← map_ratio p hn] at h1 h2 h3
  refine ⟨(memLp_map_measure_iff h1.aestronglyMeasurable hm).mp h1, ?_, ?_⟩
  · rw [integral_map hm h1.aestronglyMeasurable] at h2
    exact h2
  · rw [variance_map (by fun_prop) hm] at h3
    exact h3

private theorem logRatio_ae (p : Truth) (hn : 0 < n) :
    avgLog =ᵐ[sampleLaw n p]
      fun x ↦ (Real.log (ratio p x) + Real.log (p.1.1 * p.1.2)) - logRatio x := by
  have hp := mul_pos p.shape_pos p.scale_pos
  filter_upwards [ae_pos n p] with x hx
  have h3 : logRatio x = Real.log (avg x) - avgLog x := by simp [logRatio, avg, avgLog]
  rw [h3, ratio, Real.log_div (avg_pos hn hx).ne' hp.ne']
  ring

theorem memLp_logRatio (p : Truth) (hn : 0 < n) :
    MemLp (logRatio (ι := Fin n)) 2 (sampleLaw n p) := by
  have h := ((logMean_moments p hn).1.add (memLp_const (Real.log (p.1.1 * p.1.2)))).sub
    (avgLog_moments p hn).1
  refine h.ae_eq ?_
  filter_upwards [logRatio_ae p hn] with x hx
  simp only [Pi.sub_apply, Pi.add_apply, hx]
  ring

/-- `E W = k α - k (n α)`. -/
theorem integral_logRatio (p : Truth) (hn : 0 < n) :
    (∫ x, logRatio x ∂sampleLaw n p) = scoreGap p.1.1 - scoreGap (n * p.1.1) := by
  have hi {f : (Fin n → ℝ) → ℝ} (hf : MemLp f 2 (sampleLaw n p)) :
      Integrable f (sampleLaw n p) := hf.integrable (by norm_num)
  have h := integral_congr_ae (logRatio_ae p hn)
  have h1 : Integrable (fun x ↦ Real.log (ratio p x) + Real.log (p.1.1 * p.1.2))
      (sampleLaw n p) := (hi (logMean_moments p hn).1).add (integrable_const _)
  rw [integral_sub h1 (hi (memLp_logRatio p hn)),
    integral_add (hi (logMean_moments p hn).1) (integrable_const _),
    (avgLog_moments p hn).2.1, (logMean_moments p hn).2.1, integral_const, probReal_univ,
    one_smul, Real.log_mul p.shape_pos.ne' p.scale_pos.ne', Real.log_inv] at h
  rw [scoreGap, scoreGap]
  linarith

private theorem variance_indep_sub {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {A B L : Ω → ℝ} {c : ℝ} (hA : MemLp A 2 P) (hB : MemLp B 2 P)
    (hind : IndepFun A B P) (he : L =ᵐ[P] fun x ↦ (A x + c) - B x) :
    Var[L; P] = Var[A; P] + Var[B; P] := by
  have h1 : MemLp (fun x ↦ A x + c) 2 P := hA.add (memLp_const _)
  have h2 : IndepFun (fun x ↦ A x + c) B P := hind.comp (measurable_id.add_const c) measurable_id
  rw [variance_congr he, variance_fun_sub h1 hB, h2.covariance_eq_zero h1 hB,
    variance_add_const hA.aestronglyMeasurable]
  ring

/-- `Var W = ψ'(α) / n - ψ'(n α)`. -/
theorem variance_logRatio (p : Truth) (hn : 0 < n) :
    Var[logRatio (ι := Fin n); sampleLaw n p] =
      deriv digamma p.1.1 / n - deriv digamma (n * p.1.1) := by
  have hind : IndepFun (fun x ↦ Real.log (ratio p x)) (logRatio (ι := Fin n)) (sampleLaw n p) :=
    (indepFun_logRatio_ratio p).symm.comp Real.measurable_log measurable_id
  have h := variance_indep_sub (logMean_moments p hn).1 (memLp_logRatio p hn) hind
    (logRatio_ae p hn)
  rw [(avgLog_moments p hn).2.2, (logMean_moments p hn).2.2] at h
  linarith

/-- `E (α (W - k α))² ≤ 1 / n + 1 / n²`. -/
theorem integral_logRatio_sub_sq_le (p : Truth) (hn : 0 < n) :
    (∫ x, (p.1.1 * (logRatio x - scoreGap p.1.1)) ^ 2 ∂sampleLaw n p) ≤
      1 / n + 1 / (n : ℝ) ^ 2 := by
  have hα := p.shape_pos
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hl : 0 < n * p.1.1 := mul_pos hn' hα
  have hm := memLp_logRatio p hn
  have h1 := variance_eq_sub (hm.sub (memLp_const (scoreGap p.1.1)))
  have h2 : Var[logRatio (ι := Fin n) - fun _ ↦ scoreGap p.1.1; sampleLaw n p] =
      Var[logRatio (ι := Fin n); sampleLaw n p] := variance_sub_const hm.aestronglyMeasurable _
  have h3 : (∫ x, (logRatio (ι := Fin n) - fun _ : Fin n → ℝ ↦ scoreGap p.1.1) x ∂sampleLaw n p) =
      -scoreGap (n * p.1.1) := by
    simp only [Pi.sub_apply]
    rw [integral_sub (hm.integrable (by norm_num)) (integrable_const _), integral_logRatio p hn]
    simp
  rw [h2, h3, variance_logRatio p hn] at h1
  simp only [Pi.pow_apply, Pi.sub_apply] at h1
  simp only [mul_pow]
  rw [integral_const_mul]
  have h4 : (∫ x, (logRatio x - scoreGap p.1.1) ^ 2 ∂sampleLaw n p) =
      deriv digamma p.1.1 / n - deriv digamma (n * p.1.1) + scoreGap (n * p.1.1) ^ 2 := by
    linarith
  rw [h4]
  have h5 : p.1.1 ^ 2 * (deriv digamma p.1.1 / n - deriv digamma (n * p.1.1)) =
      curv p.1.1 / n - curv (n * p.1.1) / (n : ℝ) ^ 2 := by
    rw [curv, curv]
    field_simp
    ring
  have h6 : curv p.1.1 / n ≤ 1 / n := by
    have := (curv_lt_one hα).le
    gcongr
  have h7 : 0 ≤ curv (n * p.1.1) / (n : ℝ) ^ 2 := by
    have := curv_pos hl
    positivity
  have h8 : p.1.1 ^ 2 * scoreGap (n * p.1.1) ^ 2 ≤ 1 / (n : ℝ) ^ 2 := by
    have h9 := (scoreGap_lt_inv hl).le
    have h10 := (scoreGap_pos hl).le
    calc p.1.1 ^ 2 * scoreGap (n * p.1.1) ^ 2 ≤ p.1.1 ^ 2 * (n * p.1.1)⁻¹ ^ 2 := by gcongr
      _ = 1 / (n : ℝ) ^ 2 := by field_simp
  rw [mul_add, h5]
  linarith

/-- The deviation of `v = α / α̂` from one against the deviation of `W` from `k α`. -/
theorem abs_inv_shape_sub_one_le {a w : ℝ} (ha : 0 < a) (hw : 0 < w) :
    |a / shape w - 1| ≤ 2 * |a * (w - scoreGap a)| := by
  have hs := shape_pos hw
  have h1 := (abs_scoreGap_sub_bounds hs ha).1
  rw [scoreGap_shape hw] at h1
  have e : a / shape w - 1 = a * ((shape w)⁻¹ - a⁻¹) := by field_simp
  rw [e, abs_mul, abs_mul, abs_of_pos ha]
  have := mul_le_mul_of_nonneg_left h1 ha.le
  linarith

private theorem inv_shape_sq_le (p : Truth) (hn : 2 ≤ n) :
    ∀ᵐ x ∂sampleLaw n p, (p.1.1 / shape (logRatio x) - 1) ^ 2 ≤
      4 * (p.1.1 * (logRatio x - scoreGap p.1.1)) ^ 2 := by
  filter_upwards [ae_sample p hn] with x hx
  have h := abs_inv_shape_sub_one_le p.shape_pos hx.2
  rw [← sq_abs, ← sq_abs (p.1.1 * _)]
  calc _ ≤ (2 * |p.1.1 * (logRatio x - scoreGap p.1.1)|) ^ 2 := by gcongr
    _ = _ := by ring

private theorem integrable_logRatio_sq (p : Truth) (hn : 0 < n) :
    Integrable (fun x ↦ 4 * (p.1.1 * (logRatio x - scoreGap p.1.1)) ^ 2) (sampleLaw n p) :=
  (((memLp_logRatio p hn).sub (memLp_const _)).const_mul p.1.1).integrable_sq.const_mul 4

theorem memLp_inv_shape (p : Truth) (hn : 2 ≤ n) :
    MemLp (fun x : Fin n → ℝ ↦ p.1.1 / shape (logRatio x) - 1) 2 (sampleLaw n p) := by
  have hm : Measurable fun x : Fin n → ℝ ↦ p.1.1 / shape (logRatio x) - 1 := by fun_prop
  refine (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr ?_
  refine (integrable_logRatio_sq p (by omega)).mono' (hm.pow_const 2).aestronglyMeasurable ?_
  filter_upwards [inv_shape_sq_le p hn] with x hx
  rwa [Real.norm_of_nonneg (sq_nonneg _)]

/-- **Lemma 2.** `E (α / α̂ - 1)² ≤ 4 (1 / n + 1 / n²)` for every `n ≥ 2` and every truth. -/
theorem integral_inv_shape_sq_le (p : Truth) (hn : 2 ≤ n) :
    (∫ x, (p.1.1 / shape (logRatio x) - 1) ^ 2 ∂sampleLaw n p) ≤
      4 * (1 / n + 1 / (n : ℝ) ^ 2) := by
  refine (integral_mono_ae (memLp_inv_shape p hn).integrable_sq
    (integrable_logRatio_sq p (by omega)) (inv_shape_sq_le p hn)).trans ?_
  rw [integral_const_mul]
  have := integral_logRatio_sub_sq_le p (n := n) (by omega)
  linarith

/-- `E |α / α̂ - 1| ≤ 2 √(1 / n + 1 / n²)`. -/
theorem integral_abs_inv_shape_le (p : Truth) (hn : 2 ≤ n) :
    (∫ x, |p.1.1 / shape (logRatio x) - 1| ∂sampleLaw n p) ≤
      2 * √(1 / n + 1 / (n : ℝ) ^ 2) := by
  have hm := memLp_inv_shape p hn
  have h1 := variance_nonneg (fun x ↦ |p.1.1 / shape (logRatio x) - 1|) (sampleLaw n p)
  have h3 : MemLp (fun x : Fin n → ℝ ↦ |p.1.1 / shape (logRatio x) - 1|) 2 (sampleLaw n p) :=
    hm.abs
  rw [variance_eq_sub h3] at h1
  have h2 := integral_inv_shape_sq_le p hn
  simp only [Pi.pow_apply, sq_abs] at h1
  refine abs_le_of_sq_le_sq' ?_ (by positivity) |>.2
  rw [mul_pow, Real.sq_sqrt (by positivity)]
  linarith

/-- Chebyshev: `v = α / α̂` is close to one in probability, uniformly over all truths. -/
theorem measure_inv_shape_le (p : Truth) (hn : 2 ≤ n) {η : ℝ} (hη : 0 < η) :
    sampleLaw n p {x | η ≤ |p.1.1 / shape (logRatio x) - 1|} ≤
      ENNReal.ofReal (4 * (1 / n + 1 / (n : ℝ) ^ 2) / η ^ 2) := by
  have hi := (memLp_inv_shape p hn).integrable_sq
  have h := mul_meas_ge_le_integral_of_nonneg (ae_of_all _ fun x ↦ sq_nonneg
    (p.1.1 / shape (logRatio x) - 1)) hi (η ^ 2)
  have h1 : (sampleLaw n p).real {x | η ^ 2 ≤ (p.1.1 / shape (logRatio x) - 1) ^ 2} ≤
      4 * (1 / n + 1 / (n : ℝ) ^ 2) / η ^ 2 := by
    rw [le_div_iff₀ (by positivity), mul_comm]
    exact h.trans (integral_inv_shape_sq_le p hn)
  have he : {x : Fin n → ℝ | η ≤ |p.1.1 / shape (logRatio x) - 1|} =
      {x | η ^ 2 ≤ (p.1.1 / shape (logRatio x) - 1) ^ 2} := by
    ext x
    simp only [mem_ofPred_eq]
    rw [← sq_abs (p.1.1 / _ - 1), sq_le_sq₀ hη.le (abs_nonneg _)]
  rw [he, ← ofReal_measureReal]
  exact ENNReal.ofReal_le_ofReal h1

end Asymptotics.Uniform.GammaCorner

end
