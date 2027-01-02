module

public import Asymptotics.Uniform.GammaMoments
import TauCeti.MeasureTheory.Measure.PiWithDensity
import TauCeti.Probability.Distributions.Gamma.Pi
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Tactic

set_option linter.style.header false

/-! # The law of the shape statistic of a gamma sample as a tilted volume

Put `z i = log (x i)`. The statistic `W = log (mean x) - mean (log x)` does not change if all `z i`
are shifted by the same amount. Setting the first of them to zero leaves `n - 1` free logarithms
`y`, and `sliceRatio n y` is `W` at that point.

* `refMeasure n`: the image of Lebesgue measure on `ℝ ^ (n - 1)` under `sliceRatio n`. Its
  distribution function `refVolume n w` is the volume of `{W ≤ w}` modulo translation, the function
  `K` of the chapter. No density is used.
* `lintegral_sample`: the joint law of `W` and the logarithm of the sample mean. Up to a constant it
  is `exp (n a (t - w) - n ρ exp t) refMeasure (dw) dt` for shape `a` and rate `ρ`. In particular
  `W` has the law `exp (- n a w) refMeasure (dw)` up to a constant.

This is Step 1 of `dev/research/uniform-wilks/gamma-finite.md`.

## Deviations

The quotient by translations is represented by the slice `z 0 = 0`. Another linear slice changes
`refVolume` by a constant factor, which does not matter where it is used.
-/

public section

open Set MeasureTheory ProbabilityTheory TauCeti.Probability UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.GammaCorner

/-- The positive sample with first observation one and the other logarithms `y`. -/
@[expose] noncomputable def slice {m : ℕ} (y : Fin m → ℝ) : Fin (m + 1) → ℝ :=
  Fin.cons 1 fun i ↦ Real.exp (y i)

/-- `W` as a function of the logarithms, with the first one set to zero. -/
@[expose] noncomputable def sliceRatio (n : ℕ) (y : Fin (n - 1) → ℝ) : ℝ := logRatio (slice y)

/-- The image of Lebesgue measure on the logarithms modulo translation under `W`. -/
@[expose] noncomputable def refMeasure (n : ℕ) : Measure ℝ :=
  (volume : Measure (Fin (n - 1) → ℝ)).map (sliceRatio n)

/-- The function `K` of the chapter: the volume of `{W ≤ w}` in the logarithms of the observations
modulo translation. -/
@[expose] noncomputable def refVolume (n : ℕ) (w : ℝ) : ℝ :=
  (volume : Measure (Fin (n - 1) → ℝ)).real {y | sliceRatio n y ≤ w}

theorem slice_pos {m : ℕ} (y : Fin m → ℝ) (i : Fin (m + 1)) : 0 < slice y i := by
  refine Fin.cases ?_ (fun i ↦ ?_) i
  · simp [slice]
  · simpa [slice] using Real.exp_pos _

@[fun_prop]
theorem measurable_slice {m : ℕ} : Measurable (slice (m := m)) := by
  refine measurable_pi_iff.mpr fun i ↦ ?_
  refine Fin.cases ?_ (fun i ↦ ?_) i
  · simp [slice]
  · simp only [slice, Fin.cons_succ]
    fun_prop

@[fun_prop]
theorem measurable_sliceRatio (n : ℕ) : Measurable (sliceRatio n) :=
  measurable_logRatio.comp measurable_slice

instance (n : ℕ) : SFinite (refMeasure n) := by
  unfold refMeasure
  infer_instance

theorem refMeasure_Iic (n : ℕ) (w : ℝ) :
    refMeasure n (Iic w) = volume {y | sliceRatio n y ≤ w} := by
  rw [refMeasure, Measure.map_apply (measurable_sliceRatio n) measurableSet_Iic]
  rfl

theorem refVolume_eq (n : ℕ) (w : ℝ) : refVolume n w = (refMeasure n (Iic w)).toReal := by
  rw [refMeasure_Iic]
  rfl

/-- `W` is invariant under scaling of a positive sample. -/
theorem logRatio_smul {m : ℕ} {x : Fin (m + 1) → ℝ} (hx : ∀ i, 0 < x i) {t : ℝ} (ht : 0 < t) :
    logRatio (fun i ↦ t * x i) = logRatio x := by
  have hn : (0 : ℝ) < Fintype.card (Fin (m + 1)) := by exact_mod_cast Fintype.card_pos
  have hs : 0 < ∑ i, x i := Finset.sum_pos (fun i _ ↦ hx i) Finset.univ_nonempty
  simp only [logRatio, ← Finset.mul_sum, mul_div_assoc]
  rw [Real.log_mul ht.ne' (div_pos hs hn).ne',
    Finset.sum_congr rfl fun i _ ↦ Real.log_mul ht.ne' (hx i).ne', Finset.sum_add_distrib,
    Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
  field_simp
  ring

/-- The gamma law in the logarithmic coordinate. -/
private theorem gamma_eq_map {a ρ : ℝ} :
    gammaMeasure a ρ = ((volume : Measure ℝ).withDensity fun z ↦
      ENNReal.ofReal (Real.exp z) * gammaPDF a ρ (Real.exp z)).map Real.exp := by
  have hm : Measurable (gammaPDF a ρ) := (measurable_gammaPDFReal _ _).ennreal_ofReal
  ext A hA
  rw [Measure.map_apply Real.measurable_exp hA,
    withDensity_apply _ (Real.measurable_exp hA)]
  have h1 := lintegral_image_eq_lintegral_abs_deriv_mul (f := Real.exp) (f' := Real.exp)
    (Real.measurable_exp hA) (fun z _ ↦ (Real.hasDerivAt_exp z).hasDerivWithinAt)
    Real.exp_injective.injOn (gammaPDF a ρ)
  simp only [abs_of_pos (Real.exp_pos _)] at h1
  rw [← h1, image_preimage_eq_inter_range, Real.range_exp]
  have hpos : ∀ᵐ x ∂gammaMeasure a ρ, x ∈ Ioi (0 : ℝ) := ae_pos_gammaMeasure a ρ
  rw [← withDensity_apply _ (hA.inter measurableSet_Ioi)]
  rw [inter_comm]
  exact (Measure.measure_inter_eq_of_ae hpos).symm

private theorem gamma_density {a ρ : ℝ} (z : ℝ) :
    ENNReal.ofReal (Real.exp z) * gammaPDF a ρ (Real.exp z) =
      ENNReal.ofReal (ρ ^ a / Real.Gamma a) *
        ENNReal.ofReal (Real.exp (a * z - ρ * Real.exp z)) := by
  rw [gammaPDF_of_nonneg (Real.exp_pos z).le, ← ENNReal.ofReal_mul (Real.exp_pos z).le,
    ← ENNReal.ofReal_mul' (Real.exp_pos _).le, ← Real.exp_mul]
  congr 1
  rw [show a * z - ρ * Real.exp z = z + z * (a - 1) + -(ρ * Real.exp z) by ring, Real.exp_add,
    Real.exp_add]
  ring

/-- The sample law in the logarithms. -/
private theorem lintegral_log (m : ℕ) (p : Truth) {F : (Fin m → ℝ) → ℝ≥0∞} (hF : Measurable F) :
    ∫⁻ x, F x ∂sampleLaw m p = ENNReal.ofReal (p.1.2⁻¹ ^ p.1.1 / Real.Gamma p.1.1) ^ m *
      ∫⁻ z : Fin m → ℝ, F (fun i ↦ Real.exp (z i)) *
        ENNReal.ofReal (Real.exp (∑ i, (p.1.1 * z i - p.1.2⁻¹ * Real.exp (z i)))) := by
  have hρ := inv_pos.mpr p.scale_pos
  have := isProbabilityMeasure_gammaMeasure p.shape_pos hρ
  set ν := (volume : Measure ℝ).withDensity fun z ↦
    ENNReal.ofReal (Real.exp z) * gammaPDF p.1.1 p.1.2⁻¹ (Real.exp z) with hν
  have hgm : Measurable (gammaPDF p.1.1 p.1.2⁻¹) := (measurable_gammaPDFReal _ _).ennreal_ofReal
  have hmap : ν.map Real.exp = gammaMeasure p.1.1 p.1.2⁻¹ := gamma_eq_map.symm
  have : IsProbabilityMeasure ν := by
    rw [← Measure.isProbabilityMeasure_map_iff Real.measurable_exp.aemeasurable, hmap]
    infer_instance
  have h1 : sampleLaw m p = (Measure.pi fun _ : Fin m ↦ ν).map fun z i ↦ Real.exp (z i) := by
    rw [Measure.pi_map_pi (fun _ ↦ Real.measurable_exp.aemeasurable), hmap]
    rfl
  rw [h1, lintegral_map hF (by fun_prop), hν,
    TauCeti.pi_withDensity (fun _ : Fin m ↦ (volume : Measure ℝ)) (fun _ ↦ by fun_prop),
    lintegral_withDensity_eq_lintegral_mul _ (by fun_prop) (by fun_prop),
    ← lintegral_const_mul' _ _ (ENNReal.pow_ne_top ENNReal.ofReal_ne_top)]
  refine lintegral_congr fun z ↦ ?_
  simp only [Pi.mul_apply, gamma_density, Finset.prod_mul_distrib, Finset.prod_const,
    Finset.card_univ, Fintype.card_fin]
  rw [← ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le, ← Real.exp_sum]
  ring

/-- Logarithms as a common shift `t` and a point of the slice. -/
private theorem lintegral_shift (m : ℕ) {G : (Fin (m + 1) → ℝ) → ℝ≥0∞} (hG : Measurable G) :
    ∫⁻ z, G z = ∫⁻ y : Fin m → ℝ, ∫⁻ t : ℝ, G (fun i ↦ t + (Fin.cons 0 y : Fin (m + 1) → ℝ) i) := by
  have he := (volume_preserving_piFinSuccAbove (fun _ : Fin (m + 1) ↦ ℝ) 0).symm
  rw [← he.lintegral_comp hG, Measure.volume_eq_prod, lintegral_prod _ (by fun_prop)]
  have hc : Measurable fun q : ℝ × (Fin m → ℝ) ↦
      (fun i ↦ q.1 + (Fin.cons 0 q.2 : Fin (m + 1) → ℝ) i : Fin (m + 1) → ℝ) := by
    refine measurable_pi_iff.mpr fun i ↦ ?_
    refine Fin.cases ?_ (fun i ↦ ?_) i
    · simp only [Fin.cons_zero]; fun_prop
    · simp only [Fin.cons_succ]; fun_prop
  rw [lintegral_lintegral_swap (f := fun (y : Fin m → ℝ) (t : ℝ) ↦
    G (fun i ↦ t + (Fin.cons 0 y : Fin (m + 1) → ℝ) i))
    (hG.comp (hc.comp measurable_swap)).aemeasurable]
  refine lintegral_congr fun t ↦ ?_
  rw [← lintegral_add_left_eq_self _ (fun _ : Fin m ↦ t)]
  refine lintegral_congr fun y ↦ congrArg G (funext fun i ↦ ?_)
  refine Fin.cases ?_ (fun i ↦ ?_) i
  · simp [MeasurableEquiv.piFinSuccAbove]
  · simp [MeasurableEquiv.piFinSuccAbove]

/-- **The joint law of `W` and the log mean.** For shape `a` and scale `θ` it is
`exp (n a (t - w) - n exp t / θ) refMeasure (dw) dt` up to a constant. -/
theorem lintegral_sample {n : ℕ} (hn : 0 < n) (p : Truth) : ∃ C : ℝ≥0∞, C ≠ ∞ ∧
    ∀ F : ℝ × ℝ → ℝ≥0∞, Measurable F →
      ∫⁻ x, F (logRatio x, Real.log (avg x)) ∂sampleLaw n p =
        C * ∫⁻ w, (∫⁻ t, F (w, t) * ENNReal.ofReal
          (Real.exp (n * p.1.1 * (t - w) - n * p.1.2⁻¹ * Real.exp t))) ∂refMeasure n := by
  obtain ⟨m, rfl⟩ : ∃ m, n = m + 1 := ⟨n - 1, by omega⟩
  refine ⟨ENNReal.ofReal (p.1.2⁻¹ ^ p.1.1 / Real.Gamma p.1.1) ^ (m + 1),
    ENNReal.pow_ne_top ENNReal.ofReal_ne_top, fun F hF ↦ ?_⟩
  have hmavg : Measurable (avg (n := m + 1)) := by unfold avg; fun_prop
  rw [lintegral_log (m + 1) p (F := fun x ↦ F (logRatio x, Real.log (avg x)))
    (hF.comp (measurable_logRatio.prodMk (Real.measurable_log.comp hmavg)))]
  congr 1
  rw [lintegral_shift m (by
    refine Measurable.mul ?_ (by fun_prop)
    have h0 : Measurable fun z : Fin (m + 1) → ℝ ↦ (fun i ↦ Real.exp (z i)) := by fun_prop
    exact hF.comp ((measurable_logRatio.comp h0).prodMk
      (Real.measurable_log.comp (hmavg.comp h0))))]
  have hin : Measurable fun w : ℝ ↦ ∫⁻ t, F (w, t) * ENNReal.ofReal
      (Real.exp (((m + 1 : ℕ) : ℝ) * p.1.1 * (t - w) -
        ((m + 1 : ℕ) : ℝ) * p.1.2⁻¹ * Real.exp t)) :=
    Measurable.lintegral_prod_right' (f := fun q : ℝ × ℝ ↦ F q * ENNReal.ofReal
      (Real.exp (((m + 1 : ℕ) : ℝ) * p.1.1 * (q.2 - q.1) -
        ((m + 1 : ℕ) : ℝ) * p.1.2⁻¹ * Real.exp q.2))) (by fun_prop)
  rw [refMeasure]
  have hmap := lintegral_map (μ := volume) hin (measurable_sliceRatio (m + 1))
  refine Eq.trans ?_ hmap.symm
  refine lintegral_congr fun y ↦ ?_
  change ∫⁻ t, _ = ∫⁻ t, F (logRatio (slice (m := m) y), t) * _
  have hpos := slice_pos y
  have hA := avg_pos (Nat.succ_pos m) hpos
  refine Eq.trans ?_ (lintegral_add_right_eq_self _ (Real.log (avg (slice y))))
  refine lintegral_congr fun t ↦ ?_
  have hz (i : Fin (m + 1)) : Real.exp (t + (Fin.cons 0 y : Fin (m + 1) → ℝ) i) =
      Real.exp t * slice y i := by
    rw [Real.exp_add]
    congr 1
    refine Fin.cases ?_ (fun i ↦ ?_) i <;> simp [slice]
  have hlog (i : Fin (m + 1)) : (Fin.cons 0 y : Fin (m + 1) → ℝ) i = Real.log (slice y i) := by
    refine Fin.cases ?_ (fun i ↦ ?_) i <;> simp [slice]
  have havg : avg (fun i ↦ Real.exp t * slice y i) = Real.exp t * avg (slice y) := by
    simp only [avg, ← Finset.mul_sum, mul_div_assoc]
  have hn' : ((m + 1 : ℕ) : ℝ) ≠ 0 := by positivity
  have h3 : sliceRatio (m + 1) y = Real.log (avg (slice y)) - avgLog (slice y) := by
    change logRatio (slice (m := m) y) = _
    simp [logRatio, avg, avgLog]
  have e1 : ∑ i, slice y i = ((m + 1 : ℕ) : ℝ) * avg (slice y) := by
    rw [avg, mul_div_cancel₀ _ hn']
  have e2 : ∑ i, Real.log (slice y i) = ((m + 1 : ℕ) : ℝ) * avgLog (slice y) := by
    rw [avgLog, avg, mul_div_cancel₀ _ hn']
  simp only [hz]
  rw [logRatio_smul hpos (Real.exp_pos t), havg, Real.log_mul (Real.exp_pos t).ne' hA.ne',
    Real.log_exp]
  congr 3
  simp only [hlog, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_add_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  rw [e1, e2, Real.exp_add, Real.exp_log hA, h3]
  ring

/-- **The law of `W` is a tilted volume.** For shape `a` it is `exp (- n a w) refMeasure (dw)` up to
a constant. The reference measure does not depend on the truth. -/
theorem lintegral_logRatio {n : ℕ} (hn : 0 < n) (p : Truth) : ∃ C : ℝ≥0∞, C ≠ 0 ∧ C ≠ ∞ ∧
    ∀ f : ℝ → ℝ≥0∞, Measurable f → ∫⁻ x, f (logRatio x) ∂sampleLaw n p =
      C * ∫⁻ w, f w * ENNReal.ofReal (Real.exp (-(n * p.1.1 * w))) ∂refMeasure n := by
  obtain ⟨C, -, hC⟩ := lintegral_sample hn p
  set J := ∫⁻ t : ℝ, ENNReal.ofReal (Real.exp (n * p.1.1 * t - n * p.1.2⁻¹ * Real.exp t))
  have hf (f : ℝ → ℝ≥0∞) (hf : Measurable f) : ∫⁻ x, f (logRatio x) ∂sampleLaw n p =
      C * J * ∫⁻ w, f w * ENNReal.ofReal (Real.exp (-(n * p.1.1 * w))) ∂refMeasure n := by
    rw [hC (fun q ↦ f q.1) (by fun_prop), mul_assoc]
    congr 1
    rw [← lintegral_const_mul J (by fun_prop)]
    refine lintegral_congr fun w ↦ ?_
    rw [← lintegral_mul_const _ (by fun_prop)]
    refine lintegral_congr fun t ↦ ?_
    rw [mul_left_comm, ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
    congr 3
    ring
  have h1 := hf (fun _ ↦ 1) measurable_const
  rw [lintegral_one, measure_univ] at h1
  refine ⟨C * J, fun h ↦ by simp [h] at h1, fun h ↦ ?_, hf⟩
  rw [h, ENNReal.top_mul'] at h1
  split_ifs at h1 <;> simp at h1

/-- The volume of `{W ≤ w}` modulo translation is finite. -/
theorem refMeasure_Iic_ne_top {n : ℕ} (hn : 0 < n) (w : ℝ) : refMeasure n (Iic w) ≠ ∞ := by
  let p : Truth := ⟨(1, 1), one_pos, one_pos⟩
  obtain ⟨C, h0, -, hC⟩ := lintegral_logRatio hn p
  intro h
  have h1 := hC ((Iic w).indicator 1) (measurable_one.indicator measurableSet_Iic)
  have h2 : ∫⁻ x, (Iic w).indicator 1 (logRatio x) ∂sampleLaw n p ≤ 1 := by
    refine (lintegral_mono (g := fun _ ↦ 1) fun x ↦ ?_).trans_eq (by simp)
    exact indicator_le_self' (by simp) _
  have h3 : ENNReal.ofReal (Real.exp (-(n * p.1.1 * w))) * refMeasure n (Iic w) ≤
      ∫⁻ v, (Iic w).indicator 1 v * ENNReal.ofReal (Real.exp (-(n * p.1.1 * v))) ∂refMeasure n := by
    rw [← setLIntegral_const, ← lintegral_indicator measurableSet_Iic]
    refine lintegral_mono fun v ↦ ?_
    by_cases hv : v ∈ Iic w
    · simp only [indicator_of_mem hv, Pi.one_apply, one_mul]
      refine ENNReal.ofReal_le_ofReal (Real.exp_le_exp.mpr (neg_le_neg ?_))
      have hv' : v ≤ w := hv
      have := p.shape_pos
      gcongr
    · simp [indicator_of_notMem hv]
  rw [h, ENNReal.mul_top (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne', top_le_iff] at h3
  rw [h3, ENNReal.mul_top h0] at h1
  simp [h1] at h2

/-- `W` is positive, except on a set of volume zero. -/
theorem refMeasure_Iic_zero {n : ℕ} (hn : 2 ≤ n) : refMeasure n (Iic 0) = 0 := by
  let p : Truth := ⟨(1, 1), one_pos, one_pos⟩
  obtain ⟨C, h0, -, hC⟩ := lintegral_logRatio (show 0 < n by omega) p
  have h1 := hC ((Iic 0).indicator 1) (measurable_one.indicator measurableSet_Iic)
  have h2 : ∫⁻ x, (Iic (0 : ℝ)).indicator 1 (logRatio x) ∂sampleLaw n p = 0 := by
    refine (lintegral_congr_ae (g := fun _ ↦ 0) ?_).trans lintegral_zero
    filter_upwards [ae_sample p hn] with x hx
    exact indicator_of_notMem (by simpa using hx.2) _
  rw [h2, eq_comm, mul_eq_zero, or_iff_right h0] at h1
  have h3 := (lintegral_eq_zero_iff
    ((measurable_one.indicator measurableSet_Iic).mul (by fun_prop))).mp h1
  refine measure_mono_null (fun w hw ↦ ?_) (ae_iff.mp h3)
  change ¬ ((Iic 0).indicator 1 w * _ = (0 : ℝ≥0∞))
  rw [indicator_of_mem hw, Pi.one_apply, one_mul]
  exact (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'

end Asymptotics.Uniform.GammaCorner

end
