module

public import Asymptotics.Uniform.GammaFiniteMean
import Asymptotics.Uniform.GammaMean
import TauCeti.MeasureTheory.Integral.Pi
import TauCeti.MeasureTheory.Measure.PiWithDensity
import TauCeti.Probability.Distributions.Gamma.Pi
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar
import Mathlib.LinearAlgebra.Matrix.SchurComplement
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-! # The corner of the gamma at a fixed sample size

The sample size `n ≥ 2` is fixed and the shape tends to zero. Nothing here depends on Lemma 1 of the
chapter.

* `mean_tail_corner`, `scale_tail_corner`: along truths with shape tending to zero, the limit
  inferior of `P (D > c)` is at least `exp (-c (n - 1) / (2 n))`, for the mean and for the scale.
* `mean_cutoff_ge`, `scale_cutoff_ge`: at sample size `n`, a cutoff whose rejection probability is
  at most `1 / 20` for every truth is at least `2 log 20 n / (n - 1)`.
* `isLeast_cutoff_mean_of_growth`: under `LogRatioGrowth n`, Lemma 1 of the chapter, this is the
  smallest such cutoff for the mean.

With `t i = - a log (x i / θ)` the sample density tends to `exp (- ∑ t i)` on positive `t`, and
`D > c` holds eventually if `t i > (1 - q) mean t` for all `i`, where `q = exp (- c / (2 n))`. The
integral of the limit density over this cone is `q ^ (n - 1)`.

This is the section Finite samples of `dev/research/uniform-wilks/gamma.md`.

## Deviations

* The chapter identifies the limit law of `D` by Rényi's representation. Here Fatou's lemma gives
  the lower bound for the tail, which is all that the sharpness needs, and a linear change of
  variables gives the probability of the cone.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology TauCeti.Probability UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.GammaCorner

variable {n : ℕ}

/-! ## The function `s` far out -/

private theorem exists_le_mul_shape {δ : ℝ} (hδ : 0 < δ) (hδ1 : δ < 1) :
    ∃ w₀ > 0, ∀ w ≥ w₀, 1 - δ ≤ w * shape w := by
  have h1 := tendsto_curv_zero.eventually (eventually_ge_nhds (show 1 - δ / 2 < 1 by linarith))
  obtain ⟨b, hb, hbc⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp h1
  have hb0 : (0 : ℝ) < b := hb
  refine ⟨2 / (b * δ), by positivity, fun w hw ↦ ?_⟩
  have hw0 : 0 < w := lt_of_lt_of_le (by positivity) hw
  have ha := shape_pos hw0
  have h2 := scoreGap_lt_inv ha
  rw [scoreGap_shape hw0, lt_inv_comm₀ hw0 ha] at h2
  have h3 : shape w ≤ b * δ / 2 := by
    refine h2.le.trans ?_
    rw [inv_le_comm₀ hw0 (by positivity)]
    exact (le_of_eq (by field_simp)).trans hw
  have h4 : shape w ≤ b := by nlinarith
  have h5 := (scoreGap_sub_bounds (c := 1 - δ / 2) (C := 1) ha h4
    (fun x hx ↦ hbc ⟨ha.trans_le hx.1, hx.2⟩)
    fun x hx ↦ (curv_lt_one (ha.trans_le hx.1)).le).1
  rw [scoreGap_shape hw0] at h5
  have h6 := scoreGap_pos hb0
  have h7 := mul_le_mul_of_nonneg_right (h5.trans (sub_le_self _ h6.le)) ha.le
  have e : (1 - δ / 2) * ((shape w)⁻¹ - b⁻¹) * shape w = (1 - δ / 2) * (1 - shape w / b) := by
    field_simp
  have h8 : shape w / b ≤ δ / 2 := by
    rw [div_le_iff₀ hb0]
    linarith
  rw [e] at h7
  nlinarith

/-- `s` grows almost like the logarithm far out. -/
private theorem exists_log_le_cost {δ : ℝ} (hδ : 0 < δ) (hδ1 : δ < 1) :
    ∃ w₀ > 0, ∀ w v, w₀ ≤ w → w ≤ v →
      (1 - δ) * (Real.log v - Real.log w) ≤ cost v - cost w := by
  obtain ⟨w₀, h0, hw₀⟩ := exists_le_mul_shape hδ hδ1
  refine ⟨w₀, h0, fun w v hw hwv ↦ ?_⟩
  have hd (x : ℝ) (hx : x ∈ Ici w₀) :
      HasDerivAt (fun x ↦ cost x - (1 - δ) * Real.log x) (shape x - (1 - δ) * x⁻¹) x :=
    (hasDerivAt_cost (h0.trans_le hx)).sub
      ((Real.hasDerivAt_log (h0.trans_le hx).ne').const_mul _)
  have hm : MonotoneOn (fun x ↦ cost x - (1 - δ) * Real.log x) (Ici w₀) := by
    refine monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      fun x hx ↦ ?_
    have hx' := interior_subset hx
    have hx0 : 0 < x := h0.trans_le hx'
    rw [(hd x hx').deriv, sub_nonneg, ← div_eq_mul_inv, div_le_iff₀ hx0, mul_comm]
    exact hw₀ x hx'
  have := hm (show w ∈ Ici w₀ from hw) (show v ∈ Ici w₀ from hw.trans hwv) hwv
  simp only at this
  linarith

private theorem eventually_cost {d v w : ℝ} (hw : 0 < w) (hwv : w < v)
    (hd : d < Real.log v - Real.log w) : ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < v / a - 1 + Real.log a ∧
      d < cost (v / a - 1 + Real.log a) - cost (w / a) - a := by
  have hv : 0 < v := hw.trans hwv
  have hL : 0 < Real.log v - Real.log w := sub_pos.mpr (Real.log_lt_log hw hwv)
  obtain ⟨δ, hδ, hδ1, hδd⟩ : ∃ δ > 0, δ < 1 ∧ d < (1 - δ) * (Real.log v - Real.log w) := by
    have h1 : Tendsto (fun δ : ℝ ↦ (1 - δ) * (Real.log v - Real.log w)) (𝓝[>] 0)
        (𝓝 (Real.log v - Real.log w)) := by
      have : Continuous fun δ : ℝ ↦ (1 - δ) * (Real.log v - Real.log w) := by fun_prop
      simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds
    obtain ⟨δ, h2, h3, h4⟩ := ((h1.eventually_const_lt hd).and
      ((show ∀ᶠ δ : ℝ in 𝓝[>] 0, 0 < δ from self_mem_nhdsWithin).and
        (nhdsWithin_le_nhds (Iio_mem_nhds one_pos)))).exists
    exact ⟨δ, h3, h4, h2⟩
  obtain ⟨w₀, h0, hw₀⟩ := exists_log_le_cost hδ hδ1
  have hc1 : Tendsto (fun a : ℝ ↦ v - a + a * Real.log a) (𝓝[>] 0) (𝓝 v) := by
    have : Continuous fun a : ℝ ↦ v - a + a * Real.log a :=
      (continuous_const.sub continuous_id).add Real.continuous_mul_log
    simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds
  have hc2 : Tendsto (fun a : ℝ ↦ (1 - δ) * (Real.log (v - a + a * Real.log a) - Real.log w) - a)
      (𝓝[>] 0) (𝓝 ((1 - δ) * (Real.log v - Real.log w))) := by
    have h1 := (((hc1.log hv.ne').sub_const (Real.log w)).const_mul (1 - δ)).sub
      (tendsto_id.mono_left (nhdsWithin_le_nhds (a := (0 : ℝ)) (s := Ioi 0)))
    simpa using h1
  filter_upwards [hc2.eventually_const_lt hδd, hc1.eventually_const_lt hwv, self_mem_nhdsWithin,
    nhdsWithin_le_nhds (Iio_mem_nhds (show 0 < w / w₀ by positivity))] with a h1 h2 h3 h4
  have ha : 0 < a := h3
  have h4' : a < w / w₀ := h4
  have e : v / a - 1 + Real.log a = (v - a + a * Real.log a) / a := by field_simp
  have hw' : w₀ ≤ w / a := by
    rw [lt_div_iff₀ h0] at h4'
    rw [le_div_iff₀ ha]
    linarith
  have hle : w / a ≤ v / a - 1 + Real.log a := by
    rw [e]
    gcongr
  refine ⟨(div_pos hw ha).trans_le hle, ?_⟩
  have h5 := hw₀ _ _ hw' hle
  rw [e, Real.log_div (hw.trans h2).ne' ha.ne', Real.log_div hw.ne' ha.ne'] at h5
  rw [e]
  linarith

/-! ## The limit density and its cone -/

/-- The cone where every coordinate exceeds `1 - q` times the average. -/
private def cone (n : ℕ) (q : ℝ) : Set (Fin n → ℝ) := {t | ∀ i, (1 - q) * avg t < t i}

private theorem measurable_avg : Measurable (avg (n := n)) := by
  unfold avg
  fun_prop

private theorem measurableSet_cone (q : ℝ) : MeasurableSet (cone n q) := by
  have := measurable_avg (n := n)
  rw [cone, ofPred_forall]
  exact MeasurableSet.iInter fun i ↦ measurableSet_lt (by fun_prop) (by fun_prop)

private theorem avg_pos_of_cone (hn : 0 < n) {q : ℝ} (hq : 0 < q) {t : Fin n → ℝ}
    (ht : t ∈ cone n q) : 0 < avg t := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  have h1 : ∑ _i : Fin n, (1 - q) * avg t < ∑ i, t i :=
    Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty fun i _ ↦ ht i
  rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at h1
  have e : ∑ i, t i = n * avg t := by
    rw [avg]
    field_simp
  rw [e] at h1
  have := lt_of_mul_lt_mul_left h1 hn'.le
  by_contra h
  nlinarith

private theorem lintegral_orthant {q : ℝ} (hq : 0 < q) :
    ∫⁻ s : Fin n → ℝ, {s | ∀ i, 0 < s i}.indicator
      (fun s ↦ ENNReal.ofReal (Real.exp (-∑ i, s i / q))) s = ENNReal.ofReal q ^ n := by
  have h1 (s : Fin n → ℝ) : {s : Fin n → ℝ | ∀ i, 0 < s i}.indicator
      (fun s ↦ ENNReal.ofReal (Real.exp (-∑ i, s i / q))) s =
      ∏ i, (Ioi 0).indicator (fun t ↦ ENNReal.ofReal (Real.exp (-q⁻¹ * t))) (s i) := by
    by_cases hs : ∀ i, 0 < s i
    · rw [indicator_of_mem (show s ∈ {s | ∀ i, 0 < s i} from hs),
        Finset.prod_congr rfl fun i _ ↦ indicator_of_mem (show s i ∈ Ioi 0 from hs i) _,
        ← ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le, ← Real.exp_sum,
        ← Finset.sum_neg_distrib]
      congr 3
      funext i
      ring
    · obtain ⟨i, hi⟩ := not_forall.mp hs
      rw [indicator_of_notMem (show s ∉ {s | ∀ i, 0 < s i} from hs)]
      exact (Finset.prod_eq_zero (Finset.mem_univ i)
        (indicator_of_notMem (show s i ∉ Ioi 0 from hi) _)).symm
  have hq' : -q⁻¹ < 0 := neg_neg_of_pos (inv_pos.mpr hq)
  have h2 : ∫⁻ t, (Ioi 0).indicator (fun t ↦ ENNReal.ofReal (Real.exp (-q⁻¹ * t))) t =
      ENNReal.ofReal q := by
    rw [lintegral_indicator measurableSet_Ioi, ← ofReal_integral_eq_lintegral_ofReal
      (integrableOn_exp_mul_Ioi hq' 0) (ae_of_all _ fun _ ↦ (Real.exp_pos _).le),
      integral_exp_mul_Ioi hq' 0]
    simp
  rw [lintegral_congr h1, volume_pi, TauCeti.lintegral_fintype_prod_eq_prod (fun _ ↦ volume)
    fun _ ↦ (by fun_prop : Measurable fun t : ℝ ↦
      ENNReal.ofReal (Real.exp (-q⁻¹ * t))).indicator measurableSet_Ioi]
  simp only [h2, Finset.prod_const, Finset.card_univ, Fintype.card_fin]

/-- **The mass of the cone.** -/
private theorem lintegral_cone (hn : 0 < n) {q : ℝ} (hq : 0 < q) :
    ∫⁻ t in cone n q, ENNReal.ofReal (Real.exp (-∑ i, t i)) = ENNReal.ofReal (q ^ (n - 1)) := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  let M : Matrix (Fin n) (Fin n) ℝ := 1 + Matrix.replicateCol Unit (fun _ ↦ (1 : ℝ)) *
    Matrix.replicateRow Unit (fun _ ↦ -((1 - q) / n))
  have hdet : LinearMap.det (Matrix.toLin' M) = q := by
    rw [LinearMap.det_toLin', Matrix.det_one_add_replicateCol_mul_replicateRow]
    simp only [dotProduct, mul_one, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul]
    field_simp
    ring
  have hM (t : Fin n → ℝ) (i : Fin n) : Matrix.toLin' M t i = t i - (1 - q) * avg t := by
    rw [Matrix.toLin'_apply, Matrix.add_mulVec, Matrix.one_mulVec, Pi.add_apply,
      ← Matrix.mulVec_mulVec]
    simp only [Matrix.mulVec, dotProduct, Matrix.replicateCol_apply, Matrix.replicateRow_apply,
      Finset.univ_unique, Finset.sum_singleton, one_mul, ← Finset.mul_sum, avg]
    ring
  have hsum (t : Fin n → ℝ) : ∑ i, Matrix.toLin' M t i / q = ∑ i, t i := by
    have e : ∑ i, t i = n * avg t := by
      rw [avg]
      field_simp
    simp only [hM, ← Finset.sum_div, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, e]
    field_simp
    ring
  have hmap := Real.map_linearMap_volume_pi_eq_smul_volume_pi (f := Matrix.toLin' M)
    (by rw [hdet]; exact hq.ne')
  have hmO : MeasurableSet {s : Fin n → ℝ | ∀ i, 0 < s i} := by
    rw [ofPred_forall]
    exact MeasurableSet.iInter fun i ↦ measurableSet_lt measurable_const (measurable_pi_apply i)
  have hmF : Measurable ({s : Fin n → ℝ | ∀ i, 0 < s i}.indicator
      (fun s ↦ ENNReal.ofReal (Real.exp (-∑ i, s i / q)))) :=
    Measurable.indicator (by fun_prop) hmO
  have h1 := lintegral_orthant (n := n) hq
  have h2 := lintegral_map hmF (Matrix.toLin' M).continuous_of_finiteDimensional.measurable
    (μ := volume)
  rw [hmap, lintegral_smul_measure, h1, hdet, abs_of_pos (inv_pos.mpr hq)] at h2
  rw [← lintegral_indicator (measurableSet_cone q)]
  refine Eq.trans (lintegral_congr fun t ↦ ?_) (h2.symm.trans ?_)
  · by_cases ht : t ∈ cone n q
    · rw [indicator_of_mem ht, indicator_of_mem, hsum]
      intro i
      rw [hM]
      linarith [ht i]
    · rw [indicator_of_notMem ht, indicator_of_notMem]
      refine fun h ↦ ht fun i ↦ ?_
      have := h i
      rw [hM] at this
      linarith
  · rw [smul_eq_mul, ← ENNReal.ofReal_pow hq.le, ← ENNReal.ofReal_mul (inv_pos.mpr hq).le]
    congr 1
    obtain ⟨m, rfl⟩ : ∃ m, n = m + 1 := ⟨n - 1, by omega⟩
    rw [Nat.add_sub_cancel, pow_succ]
    field_simp

/-! ## The sample in the corner coordinates -/

/-- The sample with `t i = - a log (x i / θ)`. -/
private noncomputable def corner (p : Truth) (t : Fin n → ℝ) : Fin n → ℝ :=
  fun i ↦ p.1.2 * Real.exp (-(t i / p.1.1))

private noncomputable def cornerPdf (p : Truth) (t : ℝ) : ℝ≥0∞ :=
  ENNReal.ofReal (Real.exp (-t) * Real.exp (-Real.exp (-(t / p.1.1))) / Real.Gamma (p.1.1 + 1))

private theorem measurable_cornerPdf (p : Truth) : Measurable (cornerPdf p) := by
  unfold cornerPdf
  fun_prop

private theorem measurable_corner (p : Truth) : Measurable (corner (n := n) p) := by
  unfold corner
  fun_prop

private theorem gamma_eq_corner (p : Truth) : gammaMeasure p.1.1 p.1.2⁻¹ =
    ((volume : Measure ℝ).withDensity (cornerPdf p)).map
      (fun t ↦ p.1.2 * Real.exp (-(t / p.1.1))) := by
  have hα := p.shape_pos
  have hθ := p.scale_pos
  set f : ℝ → ℝ := fun t ↦ p.1.2 * Real.exp (-(t / p.1.1)) with hf
  have hmf : Measurable f := by fun_prop
  have hd (t : ℝ) : HasDerivAt f (-(p.1.2 / p.1.1 * Real.exp (-(t / p.1.1)))) t := by
    have h1 := (((hasDerivAt_id t).div_const p.1.1).neg.exp).const_mul p.1.2
    refine h1.congr_deriv ?_
    simp only [id, Pi.neg_apply]
    ring
  have hinj : Function.Injective f := fun a b hab ↦ by
    have h1 := Real.exp_injective (mul_left_cancel₀ hθ.ne' hab)
    have h2 := neg_injective h1
    field_simp at h2
    exact h2
  ext A hA
  rw [Measure.map_apply hmf hA, withDensity_apply _ (hmf hA)]
  have h1 := lintegral_image_eq_lintegral_abs_deriv_mul (hmf hA)
    (fun t _ ↦ (hd t).hasDerivWithinAt) hinj.injOn (gammaPDF p.1.1 p.1.2⁻¹)
  have hr : range f = Ioi 0 := by
    refine Subset.antisymm (range_subset_iff.mpr fun t ↦ mul_pos hθ (Real.exp_pos _))
      fun x (hx : 0 < x) ↦ ⟨-(p.1.1 * Real.log (x / p.1.2)), ?_⟩
    simp only [hf]
    rw [neg_div, neg_neg, mul_div_cancel_left₀ _ hα.ne', Real.exp_log (div_pos hx hθ),
      mul_div_cancel₀ _ hθ.ne']
  rw [image_preimage_eq_inter_range, hr] at h1
  have hpos : ∀ᵐ x ∂gammaMeasure p.1.1 p.1.2⁻¹, x ∈ Ioi (0 : ℝ) := ae_pos_gammaMeasure _ _
  have h2 : gammaMeasure p.1.1 p.1.2⁻¹ A = ∫⁻ x in A ∩ Ioi 0, gammaPDF p.1.1 p.1.2⁻¹ x := by
    rw [← withDensity_apply _ (hA.inter measurableSet_Ioi), inter_comm]
    exact (Measure.measure_inter_eq_of_ae hpos).symm
  rw [h2, h1]
  refine lintegral_congr fun t ↦ ?_
  have hft : 0 < f t := mul_pos hθ (Real.exp_pos _)
  rw [gammaPDF_of_nonneg hft.le, ← ENNReal.ofReal_mul (abs_nonneg _), cornerPdf, abs_neg,
    abs_of_pos (by positivity), Real.Gamma_add_one hα.ne']
  congr 1
  have hG := Real.Gamma_pos_of_pos hα
  have e1 : p.1.2⁻¹ * f t = Real.exp (-(t / p.1.1)) := by
    simp only [hf]
    field_simp
  have e2 : p.1.2⁻¹ ^ p.1.1 * f t ^ (p.1.1 - 1) =
      p.1.2⁻¹ * Real.exp (-t) * Real.exp (t / p.1.1) := by
    have h3 : f t ^ (p.1.1 - 1) = f t ^ p.1.1 * (f t)⁻¹ := by
      rw [Real.rpow_sub hft, Real.rpow_one, div_eq_mul_inv]
    rw [h3, ← mul_assoc, ← Real.mul_rpow (by positivity) hft.le, e1, ← Real.exp_mul]
    have e3 : -(t / p.1.1) * p.1.1 = -t := by field_simp
    rw [e3]
    simp only [hf]
    rw [mul_inv, ← Real.exp_neg, neg_neg]
    ring
  have e4 : p.1.2⁻¹ ^ p.1.1 / Real.Gamma p.1.1 * f t ^ (p.1.1 - 1) =
      p.1.2⁻¹ * Real.exp (-t) * Real.exp (t / p.1.1) / Real.Gamma p.1.1 := by
    rw [← e2]
    ring
  rw [e4, e1]
  have e5 : Real.exp (-(t / p.1.1)) * Real.exp (t / p.1.1) = 1 := by
    rw [← Real.exp_add]
    simp
  generalize Real.exp (-(Real.exp (-(t / p.1.1)))) = B
  generalize Real.exp (-(t / p.1.1)) = E at e5 ⊢
  generalize Real.exp (t / p.1.1) = F at e5 ⊢
  field_simp
  linear_combination B * e5

private theorem sampleLaw_corner (p : Truth) {A : Set (Fin n → ℝ)} (hA : MeasurableSet A) :
    sampleLaw n p A = ∫⁻ t : Fin n → ℝ, (corner p ⁻¹' A).indicator
      (fun t ↦ ∏ i, cornerPdf p (t i)) t := by
  have := isProbabilityMeasure_gammaMeasure p.shape_pos (inv_pos.mpr p.scale_pos)
  have hm : Measurable fun t : ℝ ↦ p.1.2 * Real.exp (-(t / p.1.1)) := by fun_prop
  have hmap := (gamma_eq_corner p).symm
  have : IsProbabilityMeasure ((volume : Measure ℝ).withDensity (cornerPdf p)) := by
    rw [← Measure.isProbabilityMeasure_map_iff hm.aemeasurable, hmap]
    infer_instance
  have h1 : sampleLaw n p = (Measure.pi fun _ : Fin n ↦
      (volume : Measure ℝ).withDensity (cornerPdf p)).map (corner p) := by
    change _ = Measure.map (fun (t : Fin n → ℝ) i ↦ p.1.2 * Real.exp (-(t i / p.1.1))) _
    rw [Measure.pi_map_pi (fun _ ↦ hm.aemeasurable), hmap]
    rfl
  rw [h1, Measure.map_apply (measurable_corner p) hA,
    TauCeti.pi_withDensity (fun _ : Fin n ↦ (volume : Measure ℝ)) (fun _ ↦ measurable_cornerPdf p),
    withDensity_apply _ (measurable_corner p hA),
    lintegral_indicator (measurable_corner p hA)]
  rfl

private theorem tendsto_cornerPdf {p : ℕ → Truth}
    (hp : Tendsto (fun k ↦ (p k).1.1) atTop (𝓝 0)) {t : ℝ} (ht : 0 < t) :
    Tendsto (fun k ↦ cornerPdf (p k) t) atTop (𝓝 (ENNReal.ofReal (Real.exp (-t)))) := by
  have h0 : Tendsto (fun k ↦ (p k).1.1) atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hp, Eventually.of_forall fun k ↦ (p k).shape_pos⟩
  have h1 : Tendsto (fun k ↦ Real.exp (-Real.exp (-(t / (p k).1.1)))) atTop (𝓝 1) := by
    have h2 : Tendsto (fun k ↦ t / (p k).1.1) atTop atTop :=
      (tendsto_inv_nhdsGT_zero.comp h0).const_mul_atTop ht
    have h3 := (Real.tendsto_exp_neg_atTop_nhds_zero.comp h2).neg
    have h4 := (Real.continuous_exp.tendsto _).comp h3
    simpa [Function.comp_def] using h4
  have h2 : Tendsto (fun k ↦ Real.Gamma ((p k).1.1 + 1)) atTop (𝓝 1) := by
    have h3 : ContinuousAt (fun l : ℝ ↦ Real.Gamma (l + 1)) 0 := by
      refine ContinuousAt.comp (g := Real.Gamma) ?_ (by fun_prop)
      rw [zero_add]
      exact (Real.hasDerivAt_Gamma_of_pos one_pos).continuousAt
    have h4 : Tendsto (fun l : ℝ ↦ Real.Gamma (l + 1)) (𝓝 0) (𝓝 1) := by
      simpa [ContinuousAt] using h3
    exact h4.comp hp
  have h3 := (h1.const_mul (Real.exp (-t))).div h2 one_ne_zero
  rw [mul_one, div_one] at h3
  exact ENNReal.tendsto_ofReal h3

/-! ## The statistics in the corner -/

/-- A value with `D ≥ 2 n (s (far x) - s W - a)` for the mean and for the scale. -/
private noncomputable def far (p : Truth) (x : Fin n → ℝ) : ℝ :=
  Real.log p.1.2 - avgLog x - 1 + Real.log p.1.1

private theorem le_stat_mean_corner (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) (hf : 0 < far p x) :
    ENNReal.ofReal (2 * n * (cost (far p x) - cost (logRatio x) - p.1.1)) ≤
      stat (fun q ↦ q.1 * q.2) n p x := by
  have hr := ratio_pos p hn hx
  have hm := avg_pos hn hx
  have hα := p.shape_pos
  have hθ := p.scale_pos
  rw [stat_mean_eq p hn hx hw]
  have h1 : far p x ≤ logRatio x + h (ratio p x) := by
    have h3 : logRatio x = Real.log (avg x) - avgLog x := by simp [logRatio, avg, avgLog]
    rw [h3, h, far]
    have e : Real.log (ratio p x) = Real.log (avg x) - (Real.log p.1.1 + Real.log p.1.2) := by
      rw [ratio, Real.log_div hm.ne' (mul_pos hα hθ).ne', Real.log_mul hα.ne' hθ.ne']
    linarith
  have h2 := strictMonoOn_cost.monotoneOn (show far p x ∈ Ioi 0 from hf)
    (show _ ∈ Ioi 0 from hf.trans_le h1) h1
  exact ENNReal.ofReal_le_ofReal (mul_le_mul_of_nonneg_left (by linarith) (by positivity))

private theorem le_stat_scale_corner (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) (hf : 0 < far p x) :
    ENNReal.ofReal (2 * n * (cost (far p x) - cost (logRatio x) - p.1.1)) ≤
      stat Prod.snd n p x := by
  have hm := avg_pos hn hx
  have hα := p.shape_pos
  have hθ := p.scale_pos
  refine le_stat _ p hn hx hw fun q hq hφ ↦ ?_
  have hq1 : 0 < q.1 := hq.1
  have hq2 : q.2 = p.1.2 := hφ
  refine mul_le_mul_of_nonneg_left ?_ (by positivity)
  have h3 : logRatio x = Real.log (avg x) - avgLog x := by simp [logRatio, avg, avgLog]
  have h1 := prof_le_neg_cost hf hq1
  -- The excess over the profile is at most `a exp (-1)`.
  have h4 := Real.log_le_sub_one_of_pos (div_pos hα hq1)
  rw [Real.log_div hα.ne' hq1.ne'] at h4
  have h5 := mul_le_mul_of_nonneg_left h4 hq1.le
  have e1 : q.1 * (p.1.1 / q.1 - 1) = p.1.1 - q.1 := by field_simp
  rw [e1] at h5
  have e2 : q.1 * h (avg x / (q.1 * q.2)) = avg x / q.2 - q.1 -
      q.1 * (Real.log (avg x) - Real.log q.1 - Real.log q.2) := by
    have h6 : 0 < q.2 := hq.2
    rw [h, Real.log_div hm.ne' (mul_pos hq1 h6).ne', Real.log_mul hq1.ne' h6.ne']
    field_simp
    ring
  have h6 : 0 < avg x / q.2 := div_pos hm hq.2
  rw [loss, e2, cost, cost, hq2]
  rw [hq2] at h6
  rw [cost] at h1
  have e3 : prof (logRatio x) q.1 = prof (far p x) q.1 + q.1 * (far p x - logRatio x) := by
    rw [prof, prof]
    ring
  rw [e3]
  have e4 : q.1 * (far p x - logRatio x) =
      q.1 * (Real.log p.1.2 - Real.log (avg x) - 1 + Real.log p.1.1) := by
    rw [far, h3]
    ring
  rw [e4]
  nlinarith

/-- For a sample in the cone the lower bound exceeds `d` eventually. -/
private theorem eventually_corner (hn : 2 ≤ n) {p : ℕ → Truth}
    (hp : Tendsto (fun k ↦ (p k).1.1) atTop (𝓝 0)) {d : ℝ} (hd : 0 ≤ d) {t : Fin n → ℝ}
    (ht : t ∈ cone n (Real.exp (-d))) (hne : ∃ i j, t i ≠ t j) :
    ∀ᶠ k in atTop, 0 < logRatio (corner (p k) t) ∧ 0 < far (p k) (corner (p k) t) ∧
      d < cost (far (p k) (corner (p k) t)) - cost (logRatio (corner (p k) t)) - (p k).1.1 := by
  have hn0 : 0 < n := by omega
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn0
  have : Nonempty (Fin n) := ⟨⟨0, hn0⟩⟩
  have hA := avg_pos_of_cone hn0 (Real.exp_pos _) ht
  obtain ⟨i₀, hi₀⟩ := Finite.exists_min t
  obtain ⟨m, hm1, hm2⟩ := exists_between (ht i₀)
  have hmA : m < avg t := by
    refine hm2.trans_le ?_
    rw [avg, le_div_iff₀ hn']
    calc t i₀ * n = ∑ _i : Fin n, t i₀ := by simp [mul_comm]
      _ ≤ _ := Finset.sum_le_sum fun i _ ↦ hi₀ i
  have hq1 : Real.exp (-d) ≤ 1 := Real.exp_le_one_iff.mpr (by linarith)
  have hm0 : 0 < m := by nlinarith
  have hw : 0 < avg t - m := by linarith
  have hlog : d < Real.log (avg t) - Real.log (avg t - m) := by
    have h1 : avg t - m < Real.exp (-d) * avg t := by linarith
    have h2 := Real.log_lt_log hw h1
    rw [Real.log_mul (Real.exp_pos _).ne' hA.ne', Real.log_exp] at h2
    linarith
  have h0 : Tendsto (fun k ↦ (p k).1.1) atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hp, Eventually.of_forall fun k ↦ (p k).shape_pos⟩
  filter_upwards [h0.eventually (eventually_cost hw (by linarith) hlog)] with k hk
  have hα := (p k).shape_pos
  have hθ := (p k).scale_pos
  have hx (i : Fin n) : 0 < corner (p k) t i := mul_pos hθ (Real.exp_pos _)
  have h1 : avgLog (corner (p k) t) = Real.log (p k).1.2 - avg t / (p k).1.1 := by
    have h2 (i : Fin n) : Real.log (corner (p k) t i) =
        Real.log (p k).1.2 - t i / (p k).1.1 := by
      rw [corner, Real.log_mul hθ.ne' (Real.exp_pos _).ne', Real.log_exp]
      ring
    simp only [avgLog, avg, h2, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div]
    field_simp
  have h2 : far (p k) (corner (p k) t) = avg t / (p k).1.1 - 1 + Real.log (p k).1.1 := by
    rw [far, h1]
    ring
  have hW : 0 < logRatio (corner (p k) t) := by
    obtain ⟨i, j, hij⟩ := hne
    refine (logRatio_pos_iff hn0 hx).mpr ⟨i, j, fun h ↦ hij ?_⟩
    have h3 := Real.exp_injective (mul_left_cancel₀ hθ.ne' h)
    have h4 := neg_injective h3
    field_simp at h4
    exact h4
  have h3 : logRatio (corner (p k) t) ≤ (avg t - m) / (p k).1.1 := by
    have e : logRatio (corner (p k) t) =
        Real.log (avg (corner (p k) t)) - avgLog (corner (p k) t) := by
      simp [logRatio, avg, avgLog]
    have h4 : avg (corner (p k) t) ≤ (p k).1.2 * Real.exp (-(m / (p k).1.1)) := by
      rw [avg, div_le_iff₀ hn']
      calc _ ≤ ∑ _i : Fin n, (p k).1.2 * Real.exp (-(m / (p k).1.1)) := by
            refine Finset.sum_le_sum fun i _ ↦ ?_
            unfold corner
            have := hm2.le.trans (hi₀ i)
            gcongr
        _ = _ := by simp [mul_comm]
    have h5 := Real.log_le_log (avg_pos hn0 hx) h4
    rw [Real.log_mul hθ.ne' (Real.exp_pos _).ne', Real.log_exp] at h5
    rw [e, h1, sub_div]
    linarith
  have h4 := strictMonoOn_cost.monotoneOn (show _ ∈ Ioi 0 from hW)
    (show _ ∈ Ioi 0 from hW.trans_le h3) h3
  refine ⟨hW, h2 ▸ hk.1, ?_⟩
  rw [h2]
  linarith [hk.2]

private theorem tail_corner {φ : ℝ × ℝ → ℝ} (hn : 2 ≤ n)
    (hφ : ∀ (p : Truth) (x : Fin n → ℝ), (∀ i, 0 < x i) → 0 < logRatio x → 0 < far p x →
      ENNReal.ofReal (2 * n * (cost (far p x) - cost (logRatio x) - p.1.1)) ≤ stat φ n p x)
    {p : ℕ → Truth} (hp : Tendsto (fun k ↦ (p k).1.1) atTop (𝓝 0)) {c : ℝ} (hc : 0 ≤ c) :
    ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) ≤
      liminf (fun k ↦ sampleLaw n (p k) {x | ENNReal.ofReal c < stat φ n (p k) x}) atTop := by
  have hn0 : 0 < n := by omega
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn0
  set d := c / (2 * n) with hd
  have hd0 : 0 ≤ d := by positivity
  set q := Real.exp (-d) with hq
  have hq0 : 0 < q := Real.exp_pos _
  let A (k : ℕ) : Set (Fin n → ℝ) := {x | 0 < logRatio x ∧ 0 < far (p k) x ∧
    d < cost (far (p k) x) - cost (logRatio x) - (p k).1.1}
  have hfar (k : ℕ) : Measurable (far (n := n) (p k)) := by
    have : Measurable (avgLog (n := n)) := by
      unfold avgLog avg
      fun_prop
    unfold far
    fun_prop
  have hA (k : ℕ) : MeasurableSet (A k) := by
    have := hfar k
    exact (measurableSet_lt measurable_const measurable_logRatio).inter
      ((measurableSet_lt measurable_const this).inter
        (measurableSet_lt (f := fun _ ↦ d) (g := fun x ↦ cost (far (p k) x) - cost (logRatio x) -
          (p k).1.1) measurable_const (by fun_prop)))
  have h1 : ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) =
      ∫⁻ t in cone n q, ENNReal.ofReal (Real.exp (-∑ i, t i)) := by
    rw [lintegral_cone hn0 hq0, hq, ← Real.exp_nat_mul, hd, Nat.cast_sub (by omega)]
    congr 2
    push_cast
    ring
  have hij : (⟨0, by omega⟩ : Fin n) ≠ ⟨1, by omega⟩ := by simp
  have hoff : ∀ᵐ t : Fin n → ℝ, t ⟨0, by omega⟩ ≠ t ⟨1, by omega⟩ := by
    let f : (Fin n → ℝ) →ₗ[ℝ] ℝ :=
      LinearMap.proj (⟨0, by omega⟩ : Fin n) - LinearMap.proj ⟨1, by omega⟩
    have hf : LinearMap.ker f ≠ ⊤ := by
      intro h
      have h2 : (Pi.single (⟨0, by omega⟩ : Fin n) (1 : ℝ)) ∈ LinearMap.ker f := h ▸ trivial
      rw [LinearMap.mem_ker] at h2
      simp [f] at h2
    have h3 := Measure.addHaar_submodule (volume : Measure (Fin n → ℝ)) _ hf
    rw [ae_iff]
    refine measure_mono_null (fun t ht ↦ ?_) h3
    have ht' : t ⟨0, by omega⟩ = t ⟨1, by omega⟩ := not_not.mp ht
    change f t = 0
    simp [f, ht']
  rw [h1, ← lintegral_indicator (measurableSet_cone q)]
  calc ∫⁻ t, (cone n q).indicator (fun t ↦ ENNReal.ofReal (Real.exp (-∑ i, t i))) t
      ≤ ∫⁻ t, liminf (fun k ↦ (corner (p k) ⁻¹' A k).indicator
          (fun t ↦ ∏ i, cornerPdf (p k) (t i)) t) atTop := by
        refine lintegral_mono_ae ?_
        filter_upwards [hoff] with t hne
        by_cases ht : t ∈ cone n q
        swap
        · rw [indicator_of_notMem ht]
          exact bot_le
        rw [indicator_of_mem ht]
        have hpos (i : Fin n) : 0 < t i := by
          have h2 := avg_pos_of_cone hn0 hq0 ht
          have h3 : q ≤ 1 := Real.exp_le_one_iff.mpr (by linarith)
          exact lt_of_le_of_lt (mul_nonneg (by linarith) h2.le) (ht i)
        have hlim : Tendsto (fun k ↦ ∏ i, cornerPdf (p k) (t i)) atTop
            (𝓝 (ENNReal.ofReal (Real.exp (-∑ i, t i)))) := by
          rw [← Finset.sum_neg_distrib, Real.exp_sum,
            ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le]
          exact ENNReal.tendsto_finsetProd_of_ne_top _
            (fun i _ ↦ tendsto_cornerPdf hp (hpos i)) fun i _ ↦ ENNReal.ofReal_ne_top
        rw [← hlim.liminf_eq]
        refine liminf_le_liminf ?_
        filter_upwards [eventually_corner hn hp hd0 ht ⟨_, _, hne⟩] with k hk
        rw [indicator_of_mem (show t ∈ corner (p k) ⁻¹' A k from hk)]
    _ ≤ liminf (fun k ↦ ∫⁻ t, (corner (p k) ⁻¹' A k).indicator
          (fun t ↦ ∏ i, cornerPdf (p k) (t i)) t) atTop := by
        refine lintegral_liminf_le fun k ↦ Measurable.indicator ?_ (measurable_corner _ (hA k))
        exact Finset.measurable_fun_prod _ fun i _ ↦
          (measurable_cornerPdf (p k)).comp (measurable_pi_apply i)
    _ ≤ _ := by
        refine liminf_le_liminf (Eventually.of_forall fun k ↦ ?_)
        rw [← sampleLaw_corner (p k) (hA k)]
        refine measure_mono_ae ?_
        filter_upwards [ae_pos n (p k)] with x hx (h2 : x ∈ A k)
        refine lt_of_lt_of_le ?_ (hφ (p k) x hx h2.1 h2.2.1)
        rw [ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc]
        have h3 := h2.2.2
        rw [hd, div_lt_iff₀ (by positivity)] at h3
        linarith

/-- **The corner for the mean.** At a fixed sample size `n ≥ 2`, along truths with shape
tending to zero, the tail of the statistic is at least `exp (-c (n - 1) / (2 n))` in the limit. -/
theorem mean_tail_corner (hn : 2 ≤ n) {p : ℕ → Truth}
    (hp : Tendsto (fun k ↦ (p k).1.1) atTop (𝓝 0)) {c : ℝ} (hc : 0 ≤ c) :
    ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) ≤ liminf (fun k ↦ sampleLaw n (p k)
      {x | ENNReal.ofReal c < stat (fun q ↦ q.1 * q.2) n (p k) x}) atTop :=
  tail_corner hn (fun p _ hx hw hf ↦ le_stat_mean_corner p (by omega) hx hw hf) hp hc

/-- **The corner for the scale.** -/
theorem scale_tail_corner (hn : 2 ≤ n) {p : ℕ → Truth}
    (hp : Tendsto (fun k ↦ (p k).1.1) atTop (𝓝 0)) {c : ℝ} (hc : 0 ≤ c) :
    ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) ≤ liminf (fun k ↦ sampleLaw n (p k)
      {x | ENNReal.ofReal c < stat Prod.snd n (p k) x}) atTop :=
  tail_corner hn (fun p _ hx hw hf ↦ le_stat_scale_corner p (by omega) hx hw hf) hp hc

/-! ## The smallest cutoff -/

/-- The cutoffs whose rejection probability at sample size `n` is at most `1 / 20` for every
truth. -/
@[expose] def validCutoffs (φ : ℝ × ℝ → ℝ) (n : ℕ) : Set ℝ≥0∞ :=
  {c | ∀ p : Truth, sampleLaw n p {x | c < stat φ n p x} ≤ 20⁻¹}

private theorem cutoff_ge {φ : ℝ × ℝ → ℝ} (hn : 2 ≤ n)
    (h : ∀ p : ℕ → Truth, Tendsto (fun k ↦ (p k).1.1) atTop (𝓝 0) → ∀ c : ℝ, 0 ≤ c →
      ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) ≤
        liminf (fun k ↦ sampleLaw n (p k) {x | ENNReal.ofReal c < stat φ n (p k) x}) atTop)
    {c : ℝ≥0∞} (hc : c ∈ validCutoffs φ n) : ENNReal.ofReal (finiteCutoff n) ≤ c := by
  by_contra! hlt
  have hct := (hlt.trans ENNReal.ofReal_lt_top).ne
  have h1 := (ENNReal.lt_ofReal_iff_toReal_lt hct).mp hlt
  have h2 := h cornerTruth (by
    have h3 := tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)
    have h4 := h3.pow 2
    simpa [cornerTruth] using h4) c.toReal ENNReal.toReal_nonneg
  rw [ENNReal.ofReal_toReal hct] at h2
  have h3 : liminf (fun k ↦ sampleLaw n (cornerTruth k)
      {x | c < stat φ n (cornerTruth k) x}) atTop ≤ 20⁻¹ :=
    (liminf_le_liminf (Eventually.of_forall fun k ↦ hc _)).trans (liminf_const _).le
  have h4 := h2.trans h3
  have e : (20⁻¹ : ℝ≥0∞) = ENNReal.ofReal (Real.exp (-finiteCutoff n * (n - 1) / (2 * n))) := by
    rw [finiteCutoff_level hn, one_div, ENNReal.ofReal_inv_of_pos (by norm_num)]
    norm_num
  rw [e, ENNReal.ofReal_le_ofReal_iff (Real.exp_pos _).le, Real.exp_le_exp] at h4
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  rw [div_le_div_iff_of_pos_right (by positivity)] at h4
  nlinarith

/-- **No smaller cutoff for the mean at sample size `n`.** -/
theorem mean_cutoff_ge (hn : 2 ≤ n) {c : ℝ≥0∞} (hc : c ∈ validCutoffs (fun q ↦ q.1 * q.2) n) :
    ENNReal.ofReal (finiteCutoff n) ≤ c :=
  cutoff_ge hn (fun _ hp _ hc ↦ mean_tail_corner hn hp hc) hc

/-- **No smaller cutoff for the scale at sample size `n`.** -/
theorem scale_cutoff_ge (hn : 2 ≤ n) {c : ℝ≥0∞} (hc : c ∈ validCutoffs Prod.snd n) :
    ENNReal.ofReal (finiteCutoff n) ≤ c :=
  cutoff_ge hn (fun _ hp _ hc ↦ scale_tail_corner hn hp hc) hc

/-- **The exact cutoff for the mean at sample size `n`, from Lemma 1.** Assume `LogRatioGrowth n`,
Lemma 1 of the chapter. Then `2 log 20 n / (n - 1)` is the smallest cutoff whose rejection
probability is at most `1 / 20` for every truth. -/
theorem isLeast_cutoff_mean_of_growth (hg : LogRatioGrowth n) (hn : 2 ≤ n) :
    IsLeast (validCutoffs (fun q ↦ q.1 * q.2) n) (ENNReal.ofReal (finiteCutoff n)) := by
  refine ⟨fun p ↦ ?_, fun c hc ↦ mean_cutoff_ge hn hc⟩
  refine (mean_tail_of_growth hg hn p (finiteCutoff_pos hn).le).trans_eq ?_
  rw [finiteCutoff_level hn, one_div, ENNReal.ofReal_inv_of_pos (by norm_num)]
  norm_num

end Asymptotics.Uniform.GammaCorner

end
