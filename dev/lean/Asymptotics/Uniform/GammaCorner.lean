module

public import Asymptotics.Uniform.LogConcaveTail
public import Mathlib.Probability.Distributions.Gamma
public import Mathlib.Probability.Independence.Basic
import Mathlib.MeasureTheory.Function.Jacobian
import TauCeti.Probability.Distributions.Dirichlet.Factorization
import Mathlib.Tactic

set_option linter.style.header false

/-! # Gamma samples: the known-shape statistic and its independence of the shape

Let `h r = r - 1 - log r`. For a gamma sample with shape `α`, rate `ρ` and `λ = n α`, put
`r = ρ (∑ x i) / λ`, the sample mean over the true mean. Then `λ r` is gamma with shape `λ`.
If the shape is known, the likelihood ratio statistic of the scale is `D_λ = 2 λ h r`.

* `gamma_tail`: if `r` has the gamma law with shape and rate `λ`, then
  `P (2 λ h r > c) ≤ exp (-c / 2)` for every `λ > 0` and every `c`.
* `sample_tail`: the same for a gamma sample.
* `lrStat_known_shape`: on positive samples `D_λ` is the likelihood ratio statistic `lrStat`.
* `indepFun_sum_of_scaleInvariant`: a scale-invariant statistic of independent gamma variables with
  a common rate is independent of their sum.
* `indepFun_logRatio_mean`: `W = log (mean x) - mean (log x)` is independent of the mean.

These are Lemma 1 and the independence used in Step 2 of
`dev/research/uniform-wilks/gamma.md`.

## Deviations

* The written Lemma 1 states that `λ h r` is below a unit exponential in likelihood-ratio order.
  Only its consequence, the tail bound, is proved. The later steps of the chapter use nothing else.
  The proof applies the log-concave tail bound to the density of `log r`.
* Independence follows from the vendored factorization of gamma vectors into their sum and their
  normalized vector, not from Basu's theorem or Laplace transforms.
* The laws are those of independent coordinates on a product space.
-/

public section

open Set MeasureTheory ProbabilityTheory TauCeti TauCeti.Probability
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.GammaCorner

/-- The loss `r - 1 - log r`. -/
@[expose] noncomputable def h (r : ℝ) : ℝ := r - 1 - Real.log r

@[fun_prop]
theorem measurable_h : Measurable h :=
  (measurable_id.sub_const 1).sub Real.measurable_log

theorem h_nonneg {r : ℝ} (hr : 0 < r) : 0 ≤ h r := by
  have := Real.log_le_sub_one_of_pos hr
  unfold h
  linarith

/-- The density of `log r` up to a constant. -/
private noncomputable def g (l v : ℝ) : ℝ≥0∞ := ENNReal.ofReal (Real.exp (l * (v + 1 - Real.exp v)))

private theorem logConcave_g {l : ℝ} (hl : 0 < l) : LogConcave (g l) := by
  refine logConcave_ofReal_exp_iff.mpr (ConcaveOn.smul hl.le ?_)
  exact (((concaveOn_id convex_univ).add_const 1).sub convexOn_exp)

private theorem g_eq (l v : ℝ) :
    g l v = ENNReal.ofReal (Real.exp (-(l * h (Real.exp v)))) := by
  rw [g, h, Real.log_exp]
  congr 2
  ring

private theorem iSup_g {l : ℝ} (hl : 0 < l) : ⨆ v, g l v = 1 := by
  refine le_antisymm (iSup_le fun v ↦ ?_) ?_
  · rw [g_eq, ENNReal.ofReal_le_one, Real.exp_le_one_iff, neg_nonpos]
    exact mul_nonneg hl.le (h_nonneg (Real.exp_pos v))
  · refine le_trans (le_of_eq ?_) (le_iSup (g l) 0)
    simp [g]

/-- The gamma law in the logarithmic coordinate. -/
private theorem gamma_apply {l : ℝ} (hl : 0 < l) {A : Set ℝ} (hA : MeasurableSet A) :
    gammaMeasure l l A = ENNReal.ofReal (l ^ l / Real.Gamma l * Real.exp (-l)) *
      ∫⁻ v in Real.exp ⁻¹' A, g l v := by
  have hK : 0 ≤ l ^ l / Real.Gamma l * Real.exp (-l) := by
    have := Real.Gamma_pos_of_pos hl
    positivity
  have hpre : MeasurableSet (Real.exp ⁻¹' A) := Real.measurable_exp hA
  have himg : Real.exp '' (Real.exp ⁻¹' A) = A ∩ Ioi 0 := by
    rw [image_preimage_eq_inter_range, Real.range_exp]
  have hzero : ∫⁻ x in A ∩ Iic 0, gammaPDF l l x = 0 := by
    refine le_antisymm ((lintegral_mono_set inter_subset_right).trans ?_) bot_le
    rw [setLIntegral_congr Iio_ae_eq_Iic.symm, lintegral_gammaPDF_of_nonpos le_rfl]
  have hsplit : gammaMeasure l l A = ∫⁻ x in A ∩ Ioi 0, gammaPDF l l x := by
    rw [gammaMeasure, withDensity_apply _ hA,
      ← lintegral_inter_add_sdiff (gammaPDF l l) A (measurableSet_Ioi (a := (0 : ℝ))),
      sdiff_eq, compl_Ioi, hzero, add_zero]
  rw [hsplit, ← himg, lintegral_image_eq_lintegral_abs_deriv_mul hpre
    (fun v _ ↦ (Real.hasDerivAt_exp v).hasDerivWithinAt) Real.exp_injective.injOn,
    ← lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
  refine lintegral_congr fun v ↦ ?_
  have he := Real.exp_pos v
  rw [gammaPDF_of_nonneg he.le, g, ← ENNReal.ofReal_mul (abs_nonneg _), ← ENNReal.ofReal_mul hK,
    abs_of_pos he, ← Real.exp_mul]
  congr 1
  have h1 : Real.exp (l * (v + 1 - Real.exp v)) =
      Real.exp v * Real.exp (v * (l - 1)) * Real.exp (-(l * Real.exp v)) * Real.exp l := by
    rw [← Real.exp_add, ← Real.exp_add, ← Real.exp_add]
    congr 1
    ring
  have h2 : Real.exp (-l) * Real.exp l = 1 := by rw [← Real.exp_add]; simp
  rw [h1]
  linear_combination (-(l ^ l / Real.Gamma l * Real.exp v * Real.exp (v * (l - 1)) *
    Real.exp (-(l * Real.exp v)))) * h2

/-- **The tail in Lemma 1.** If `l r` is gamma with shape `l`, then `2 l h r` has a smaller tail
than `χ²₂`, for every `l > 0`. -/
theorem gamma_tail {l : ℝ} (hl : 0 < l) (c : ℝ) :
    gammaMeasure l l {r | c < 2 * l * h r} ≤ ENNReal.ofReal (Real.exp (-c / 2)) := by
  have hp := isProbabilityMeasure_gammaMeasure hl hl
  have hm : MeasurableSet {r | c < 2 * l * h r} :=
    measurableSet_lt measurable_const (by fun_prop)
  have hset : Real.exp ⁻¹' {r | c < 2 * l * h r} =
      {v | g l v < ENNReal.ofReal (Real.exp (-c / 2)) * ⨆ a, g l a} := by
    ext v
    rw [iSup_g hl, mul_one]
    change c < 2 * l * h (Real.exp v) ↔ g l v < _
    rw [g_eq, ENNReal.ofReal_lt_ofReal_iff (Real.exp_pos _), Real.exp_lt_exp]
    constructor <;> intro h <;> linarith
  rw [gamma_apply hl hm, hset]
  refine (mul_le_mul_right (LogConcaveTail.setLIntegral_lt_mul_iSup_le (logConcave_g hl) _)
    _).trans_eq ?_
  have hu := gamma_apply hl MeasurableSet.univ
  rw [measure_univ, preimage_univ, setLIntegral_univ] at hu
  rw [mul_left_comm, ← hu, mul_one]

variable {ι : Type*} [Fintype ι]

/-- The tail bound for a sample. Here `r = ρ (∑ x i) / (n α)` is the sample mean over the
true mean `α / ρ`. -/
theorem sample_tail [Nonempty ι] {α ρ : ℝ} (hα : 0 < α) (hρ : 0 < ρ) (c : ℝ) :
    Measure.pi (fun _ : ι ↦ gammaMeasure α ρ)
      {x | c < 2 * (Fintype.card ι * α) *
        h (ρ / (Fintype.card ι * α) * ∑ i, x i)} ≤ ENNReal.ofReal (Real.exp (-c / 2)) := by
  have hl : 0 < Fintype.card ι * α := mul_pos (by exact_mod_cast Fintype.card_pos) hα
  have hs : (Measure.pi fun _ : ι ↦ gammaMeasure α ρ).map
      (fun x ↦ ρ / (Fintype.card ι * α) * ∑ i, x i) =
      gammaMeasure (Fintype.card ι * α) (Fintype.card ι * α) := by
    have h1 := map_sum_pi_gammaMeasure (ι := ι) (a := fun _ ↦ α) (fun _ ↦ hα) hρ
    rw [Finset.sum_const, Finset.card_univ, nsmul_eq_mul] at h1
    have h2 := gammaMeasure_map_const_mul (a := Fintype.card ι * α) (r := ρ) (div_pos hρ hl)
    rw [← h1, Measure.map_map (by fun_prop) (by fun_prop), div_div_cancel₀ hρ.ne'] at h2
    exact h2
  refine le_trans (le_of_eq ?_) (gamma_tail hl c)
  rw [← hs, Measure.map_apply (by fun_prop) (measurableSet_lt measurable_const (by fun_prop))]
  rfl

/-- On a positive sample the likelihood ratio statistic of the rate, or of the scale or the mean,
with known shape `α` is `2 n α h r`. -/
theorem lrStat_known_shape [Nonempty ι] {α ρ : ℝ} (hα : 0 < α) (hρ : 0 < ρ) {x : ι → ℝ}
    (hx : ∀ i, 0 < x i) :
    lrStat (fun θ ↦ ENNReal.log (∏ i, gammaPDF α θ (x i))) (Ioi 0) {ρ} =
      ENNReal.ofReal (2 * (Fintype.card ι * α) * h (ρ / (Fintype.card ι * α) * ∑ i, x i)) := by
  have hl : 0 < Fintype.card ι * α := mul_pos (by exact_mod_cast Fintype.card_pos) hα
  have hs : 0 < ∑ i, x i := Finset.sum_pos (fun i _ ↦ hx i) Finset.univ_nonempty
  set l := Fintype.card ι * α with hldef
  set s := ∑ i, x i with hsdef
  let K := ∑ i, ((α - 1) * Real.log (x i) - Real.log (Real.Gamma α))
  let L : ℝ → ℝ := fun θ ↦ l * Real.log θ - θ * s + K
  have hL {θ : ℝ} (hθ : 0 < θ) :
      ENNReal.log (∏ i, gammaPDF α θ (x i)) = ((L θ : ℝ) : EReal) := by
    have hi (i : ι) : gammaPDF α θ (x i) = ENNReal.ofReal (Real.exp
        (α * Real.log θ - θ * x i + ((α - 1) * Real.log (x i) - Real.log (Real.Gamma α)))) := by
      rw [gammaPDF_of_nonneg (hx i).le, Real.rpow_def_of_pos hθ, Real.rpow_def_of_pos (hx i)]
      congr 1
      nth_rw 1 [← Real.exp_log (Real.Gamma_pos_of_pos hα)]
      rw [← Real.exp_sub, ← Real.exp_add, ← Real.exp_add]
      congr 1
      ring
    simp only [hi]
    rw [← ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le, ← Real.exp_sum,
      ENNReal.log_ofReal_of_pos (Real.exp_pos _), Real.log_exp]
    congr 1
    simp only [L, K, hldef, hsdef, Finset.sum_add_distrib, Finset.sum_sub_distrib,
      Finset.mul_sum, Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
    ring
  have hmax : ⨆ θ ∈ Ioi (0 : ℝ), ((L θ : ℝ) : EReal) = ((L (l / s) : ℝ) : EReal) := by
    refine le_antisymm (iSup₂_le fun θ hθ ↦ EReal.coe_le_coe_iff.mpr ?_)
      (le_iSup₂ (f := fun θ (_ : θ ∈ Ioi (0 : ℝ)) ↦ ((L θ : ℝ) : EReal)) (l / s) (div_pos hl hs))
    have hθ' : 0 < θ := hθ
    have h1 := Real.log_le_sub_one_of_pos (mul_pos hθ' (div_pos hs hl))
    rw [Real.log_mul hθ'.ne' (div_pos hs hl).ne', Real.log_div hs.ne' hl.ne'] at h1
    have h2 := mul_le_mul_of_nonneg_left h1 hl.le
    have e1 : l * (θ * (s / l) - 1) = θ * s - l := by field_simp
    have e2 : l / s * s = l := div_mul_cancel₀ _ hs.ne'
    simp only [L, Real.log_div hl.ne' hs.ne', e2]
    rw [e1] at h2
    linarith
  rw [lrStat_congr (ℓ' := fun θ ↦ ((L θ : ℝ) : EReal)) (fun θ hθ ↦ hL hθ)
    (by rintro θ rfl; exact hL hρ), lrStat, iSup_singleton, hmax,
    ite_eq_right (by simp), ← EReal.coe_sub, EReal.real_coe_toENNReal, ← ENNReal.ofReal_ofNat,
    ← ENNReal.ofReal_mul (by norm_num)]
  congr 1
  have e2 : l / s * s = l := div_mul_cancel₀ _ hs.ne'
  have e3 : l * (ρ / l * s) = ρ * s := by field_simp
  simp only [L, h, Real.log_div hl.ne' hs.ne', e2,
    Real.log_mul (div_pos hρ hl).ne' hs.ne', Real.log_div hρ.ne' hl.ne']
  linear_combination (-2) * e3

/-- **Independence of the sum.** A statistic that does not change when a positive sample is
rescaled is independent of the sum of independent gamma variables with a common rate. -/
theorem indepFun_sum_of_scaleInvariant {E : Type*} [MeasurableSpace E] {a : ι → ℝ} {ρ : ℝ}
    (ha : ∀ i, 0 < a i) (hρ : 0 < ρ) {W : (ι → ℝ) → E} (hW : Measurable W)
    (hinv : ∀ x : ι → ℝ, (∀ i, 0 < x i) → ∀ t > 0, W (fun i ↦ t * x i) = W x) :
    IndepFun W (fun x ↦ ∑ i, x i) (Measure.pi fun i ↦ gammaMeasure (a i) ρ) := by
  have hp (i : ι) := isProbabilityMeasure_gammaMeasure (ha i) hρ
  have hind := indepFun_dirichletNormalize_sum_of_hasLaw_gammaMeasure
    (P := Measure.pi fun i ↦ gammaMeasure (a i) ρ) (X := fun i x ↦ x i) ha hρ
    (iIndepFun_pi (X := fun _ ↦ id) fun _ ↦ aemeasurable_id)
    fun i ↦ ⟨(measurable_pi_apply i).aemeasurable, (measurePreserving_eval _ i).map_eq⟩
  have hφ : Measurable fun y : EuclideanSpace ℝ ι ↦ W fun i ↦ y i :=
    hW.comp (by fun_prop)
  refine (hind.comp hφ measurable_id).congr ?_ (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [ae_pos_pi_gammaMeasure a fun _ ↦ ρ] with x hx
  rcases isEmpty_or_nonempty ι with he | he
  · exact congrArg W (Subsingleton.elim _ _)
  · have hs : 0 < ∑ i, x i := Finset.sum_pos (fun i _ ↦ hx i) Finset.univ_nonempty
    refine (congrArg W (funext fun i ↦ ?_)).trans (hinv x hx (∑ i, x i)⁻¹ (inv_pos.mpr hs))
    simp [div_eq_inv_mul]

/-- The statistic `W = log (mean x) - mean (log x)` that carries the shape of a gamma sample. -/
@[expose] noncomputable def logRatio (x : ι → ℝ) : ℝ :=
  Real.log ((∑ i, x i) / Fintype.card ι) - (∑ i, Real.log (x i)) / Fintype.card ι

/-- The sample mean and `W` are independent for a gamma sample of any size. -/
theorem indepFun_logRatio_mean {α ρ : ℝ} (hα : 0 < α) (hρ : 0 < ρ) :
    IndepFun (logRatio (ι := ι)) (fun x ↦ (∑ i, x i) / Fintype.card ι)
      (Measure.pi fun _ ↦ gammaMeasure α ρ) := by
  have hm : Measurable (logRatio (ι := ι)) := by
    unfold logRatio
    fun_prop
  refine (indepFun_sum_of_scaleInvariant (fun _ ↦ hα) hρ hm fun x hx t ht ↦ ?_).comp
    measurable_id (measurable_id.div_const (Fintype.card ι : ℝ))
  rcases isEmpty_or_nonempty ι with he | he
  · simp [logRatio]
  have hn : (0 : ℝ) < Fintype.card ι := by exact_mod_cast Fintype.card_pos
  have hs : 0 < ∑ i, x i := Finset.sum_pos (fun i _ ↦ hx i) Finset.univ_nonempty
  simp only [logRatio, ← Finset.mul_sum, mul_div_assoc]
  rw [Real.log_mul ht.ne' (div_pos hs hn).ne',
    Finset.sum_congr rfl fun i _ ↦ Real.log_mul ht.ne' (hx i).ne', Finset.sum_add_distrib,
    Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
  field_simp
  ring

end Asymptotics.Uniform.GammaCorner

end
