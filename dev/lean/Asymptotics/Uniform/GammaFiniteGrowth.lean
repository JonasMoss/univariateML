module

public import Mathlib.MeasureTheory.Measure.Prod
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.Analysis.Calculus.Deriv.Basic
public import Mathlib.Analysis.SpecialFunctions.Exp
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.MeasureTheory.Group.LIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-! # A tail bound from the growth of a distribution function

Let `ν` be a measure on `(0, ∞)` and `s` an increasing function such that
`ν (0, w] exp (-k s w)` is nondecreasing. Let `w` and `t` be positive with joint law proportional to
`E (w + t) ω t ν (dw) dt`, where `ω` is nonincreasing. Then
`P (s (w + t) - s w > d) ≤ exp (-k d)` for every `d ≥ 0`.

* `setLIntegral_le_mul_of_monotone`: if a lower part has at most the share `q` of the mass, then it
  has at most the share `q` of the integral of a nondecreasing function.
* `growth_tail`: the bound above, without normalization.
* `exists_antitone_density`: the image of Lebesgue measure on `(0, ∞)` under an increasing
  convex function onto `(0, ∞)` has a nonincreasing density.

This is the argument of Step 2 of `dev/research/uniform-wilks/gamma-finite.md`.

## Deviations

The chapter conditions on `w + t`. Here this is Tonelli's theorem and a translation.
-/

public section

open Filter Set MeasureTheory Topology
open scoped ENNReal

namespace Asymptotics.Uniform

/-- If `A` has at most the share `q` of the mass of `B` and `f` is smaller on `A` than on the rest
of `B`, then `A` has at most the share `q` of the integral of `f`. -/
theorem setLIntegral_le_mul_of_monotone {α : Type*} [MeasurableSpace α] {ν : Measure α}
    {f : α → ℝ≥0∞} {A B : Set α} (hA : MeasurableSet A) (hAB : A ⊆ B) {m q : ℝ≥0∞}
    (hq : q ≤ 1) (h1 : ∀ x ∈ A, f x ≤ m) (h2 : ∀ x ∈ B \ A, m ≤ f x) (hB : MeasurableSet B)
    (hfin : ν A ≠ ∞) (h : ν A ≤ q * ν B) : ∫⁻ x in A, f x ∂ν ≤ q * ∫⁻ x in B, f x ∂ν := by
  have hqt : q ≠ ∞ := (hq.trans_lt ENNReal.one_lt_top).ne
  have e1 (c : ℝ≥0∞) : c = q * c + (1 - q) * c := by
    rw [← add_mul, add_tsub_cancel_of_le hq, one_mul]
  have hsB : ∫⁻ x in B, f x ∂ν = (∫⁻ x in A, f x ∂ν) + ∫⁻ x in B \ A, f x ∂ν := by
    rw [← lintegral_inter_add_sdiff f B hA, inter_eq_self_of_subset_right hAB]
  have hνB : ν B = ν A + ν (B \ A) := by
    rw [← measure_inter_add_sdiff B hA, inter_eq_self_of_subset_right hAB]
  have h3 : (1 - q) * ν A ≤ q * ν (B \ A) := by
    rw [hνB, mul_add] at h
    nth_rw 1 [e1 (ν A)] at h
    exact (ENNReal.add_le_add_iff_left (ENNReal.mul_ne_top hqt hfin)).mp h
  have h4 : ∫⁻ x in A, f x ∂ν ≤ m * ν A := by
    rw [← setLIntegral_const]
    exact setLIntegral_mono' hA h1
  have h5 : m * ν (B \ A) ≤ ∫⁻ x in B \ A, f x ∂ν := by
    rw [← setLIntegral_const]
    exact setLIntegral_mono' (hB.diff hA) h2
  rw [hsB, mul_add]
  nth_rw 1 [e1 (∫⁻ x in A, f x ∂ν)]
  refine add_le_add le_rfl ?_
  calc (1 - q) * ∫⁻ x in A, f x ∂ν ≤ (1 - q) * (m * ν A) := by gcongr
    _ = m * ((1 - q) * ν A) := by ring
    _ ≤ m * (q * ν (B \ A)) := by gcongr
    _ = q * (m * ν (B \ A)) := by ring
    _ ≤ _ := by gcongr

/-- The bound at a fixed value `v` of the sum. -/
private theorem growth_slice {ν : Measure ℝ} {s : ℝ → ℝ} {k d v : ℝ} (hk : 0 ≤ k) (hd : 0 ≤ d)
    (hs : ContinuousOn s (Ioi 0)) (hsm : StrictMonoOn s (Ioi 0)) (h0 : ν (Iic 0) = 0)
    (hfin : ∀ w, ν (Iic w) ≠ ∞)
    (hgrow : ∀ w v, 0 < w → w ≤ v →
      ν (Iic w) ≤ ENNReal.ofReal (Real.exp (-(k * (s v - s w)))) * ν (Iic v))
    {ω : ℝ → ℝ≥0∞} (hω : Antitone ω) :
    ∫⁻ w in {w | 0 < w ∧ w < v ∧ d < s v - s w}, ω (v - w) ∂ν ≤
      ENNReal.ofReal (Real.exp (-(k * d))) * ∫⁻ w in Ioo 0 v, ω (v - w) ∂ν := by
  rcases hd.eq_or_lt with rfl | hd
  · rw [mul_zero, neg_zero, Real.exp_zero, ENNReal.ofReal_one, one_mul]
    exact lintegral_mono_set fun w hw ↦ ⟨hw.1, hw.2.1⟩
  by_cases hA : {w | 0 < w ∧ w < v ∧ d < s v - s w} = ∅
  · rw [hA]
    simp
  obtain ⟨w₀, h1, h2, h3⟩ := nonempty_iff_ne_empty.mpr hA
  have hv : 0 < v := h1.trans h2
  have hc : ContinuousOn s (Icc w₀ v) := hs.mono fun x hx ↦ h1.trans_le hx.1
  obtain ⟨w₁, hw₁, he⟩ := intermediate_value_Icc h2.le hc
    (show s v - d ∈ Icc (s w₀) (s v) from ⟨by linarith, by linarith⟩)
  have hw0 : 0 < w₁ := h1.trans_le hw₁.1
  have hwv : w₁ < v := lt_of_le_of_ne hw₁.2 fun h ↦ by rw [h] at he; linarith
  have hsub : {w | 0 < w ∧ w < v ∧ d < s v - s w} ⊆ Ioc 0 w₁ := by
    intro w hw
    refine ⟨hw.1, not_lt.mp fun h ↦ ?_⟩
    have := hsm hw0 hw.1 h
    linarith [hw.2.2]
  refine (lintegral_mono_set hsub).trans ?_
  have hIoo : ν (Ioo 0 v) = ν (Iio v) := by
    refine le_antisymm (measure_mono fun _ h ↦ h.2) ?_
    calc ν (Iio v) ≤ ν (Iic 0 ∪ Ioo 0 v) := measure_mono fun x (hx : x < v) ↦
          (le_or_gt x 0).imp id fun h ↦ ⟨h, hx⟩
      _ ≤ _ := (measure_union_le _ _).trans (by rw [h0, zero_add])
  refine setLIntegral_le_mul_of_monotone (m := ω (v - w₁)) measurableSet_Ioc
    (show Ioc 0 w₁ ⊆ Ioo 0 v from fun w hw ↦ ⟨hw.1, hw.2.trans_lt hwv⟩)
    (ENNReal.ofReal_le_one.mpr (Real.exp_le_one_iff.mpr (by nlinarith)))
    (fun w hw ↦ hω (by linarith [hw.2])) (fun w hw ↦ hω ?_) measurableSet_Ioo
    (ne_top_of_le_ne_top (hfin w₁) (measure_mono (show Ioc 0 w₁ ⊆ Iic w₁ from fun _ h ↦ h.2))) ?_
  · have : w₁ < w := not_le.mp fun h ↦ hw.2 ⟨hw.1.1, h⟩
    linarith
  -- The growth bound up to the open end `v`.
  have hlim : Tendsto (fun u ↦ ENNReal.ofReal (Real.exp (-(k * (s u - s w₁)))) * ν (Iio v))
      (𝓝[<] v) (𝓝 (ENNReal.ofReal (Real.exp (-(k * d))) * ν (Iio v))) := by
    have hcs : Tendsto s (𝓝[<] v) (𝓝 (s v)) :=
      ((hs.continuousAt (Ioi_mem_nhds hv)).tendsto).mono_left nhdsWithin_le_nhds
    have h4 := ((hcs.sub_const (s w₁)).const_mul k).neg
    rw [show s v - s w₁ = d by linarith] at h4
    exact ENNReal.Tendsto.mul_const (ENNReal.tendsto_ofReal
      ((Real.continuous_exp.tendsto _).comp h4))
      (.inl (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne')
  rw [hIoo]
  refine (measure_mono (show Ioc 0 w₁ ⊆ Iic w₁ from fun _ h ↦ h.2)).trans (ge_of_tendsto hlim ?_)
  filter_upwards [Ioo_mem_nhdsLT hwv] with u hu
  refine (hgrow w₁ u hw0 hu.1.le).trans ?_
  gcongr
  exact hu.2

/-- **The growth of the distribution function bounds the tail.** -/
theorem growth_tail {ν : Measure ℝ} [SFinite ν] {s : ℝ → ℝ} {k d : ℝ} (hk : 0 ≤ k) (hd : 0 ≤ d)
    (hms : Measurable s) (hs : ContinuousOn s (Ioi 0)) (hsm : StrictMonoOn s (Ioi 0))
    (h0 : ν (Iic 0) = 0) (hfin : ∀ w, ν (Iic w) ≠ ∞)
    (hgrow : ∀ w v, 0 < w → w ≤ v →
      ν (Iic w) ≤ ENNReal.ofReal (Real.exp (-(k * (s v - s w)))) * ν (Iic v))
    {ω E : ℝ → ℝ≥0∞} (hω : Antitone ω) (hE : Measurable E) :
    ∫⁻ w in Ioi 0, (∫⁻ t in Ioi 0, {t | d < s (w + t) - s w}.indicator
        (fun t ↦ E (w + t)) t * ω t) ∂ν ≤
      ENNReal.ofReal (Real.exp (-(k * d))) *
        ∫⁻ w in Ioi 0, (∫⁻ t in Ioi 0, E (w + t) * ω t) ∂ν := by
  have hωm : Measurable ω := hω.measurable
  -- Tonelli in the coordinates `w` and `v = w + t`.
  have key (S : Set (ℝ × ℝ)) (hS : MeasurableSet S) :
      ∫⁻ w in Ioi 0, (∫⁻ t in Ioi 0, S.indicator (fun _ ↦ 1) (w, w + t) * (E (w + t) * ω t)) ∂ν =
      ∫⁻ v, E v * ∫⁻ w in {w | 0 < w ∧ w < v ∧ (w, v) ∈ S}, ω (v - w) ∂ν := by
    have hS' (v : ℝ) : MeasurableSet {w | 0 < w ∧ w < v ∧ (w, v) ∈ S} :=
      measurableSet_Ioi.inter (measurableSet_Iio.inter (measurable_prodMk_right hS))
    have hmT : MeasurableSet {q : ℝ × ℝ | q.1 < q.2 ∧ q ∈ S} :=
      (measurableSet_lt measurable_fst measurable_snd).inter hS
    have h1 (w : ℝ) : ∫⁻ t in Ioi 0, S.indicator (fun _ ↦ 1) (w, w + t) * (E (w + t) * ω t) =
        ∫⁻ v, {q : ℝ × ℝ | q.1 < q.2 ∧ q ∈ S}.indicator (fun _ ↦ 1) (w, v) *
          (E v * ω (v - w)) := by
      rw [← lintegral_indicator measurableSet_Ioi]
      refine Eq.trans ?_ (lintegral_add_left_eq_self _ w)
      refine lintegral_congr fun t ↦ ?_
      by_cases ht : 0 < t
      · by_cases hq : (w, w + t) ∈ S <;> simp [indicator, ht, hq]
      · simp [indicator, ht]
    simp only [h1]
    rw [lintegral_lintegral_swap (Measurable.aemeasurable (by
      refine Measurable.mul (f := fun q : ℝ × ℝ ↦
        {q : ℝ × ℝ | q.1 < q.2 ∧ q ∈ S}.indicator (fun _ ↦ 1) (q.1, q.2)) ?_ (by fun_prop)
      exact measurable_const.indicator hmT))]
    refine lintegral_congr fun v ↦ ?_
    rw [← lintegral_const_mul _ (by fun_prop), ← lintegral_indicator measurableSet_Ioi,
      ← lintegral_indicator (hS' v)]
    refine lintegral_congr fun w ↦ ?_
    by_cases hw : 0 < w <;> by_cases h2 : w < v <;> by_cases h3 : (w, v) ∈ S <;>
      simp [indicator, hw, h2, h3]
  have e1 := key {q | d < s q.2 - s q.1} (measurableSet_lt measurable_const (by fun_prop))
  have e2 := key univ .univ
  simp only [mem_univ, and_true, indicator_univ, one_mul] at e2
  have e3 (w t : ℝ) : {t | d < s (w + t) - s w}.indicator (fun t ↦ E (w + t)) t * ω t =
      {q : ℝ × ℝ | d < s q.2 - s q.1}.indicator (fun _ ↦ (1 : ℝ≥0∞)) (w, w + t) *
        (E (w + t) * ω t) := by
    by_cases h : d < s (w + t) - s w <;> simp [indicator, h]
  simp only [e3]
  rw [e1, e2, ← lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
  refine lintegral_mono fun v ↦ ?_
  rw [mul_left_comm]
  gcongr
  exact growth_slice hk hd hs hsm h0 hfin hgrow hω

/-- The image of Lebesgue measure on `(0, ∞)` under a function with a positive nondecreasing
derivative that maps `(0, ∞)` onto itself has a nonincreasing density. -/
theorem exists_antitone_density {φ φ' : ℝ → ℝ} (hd : ∀ u > 0, HasDerivAt φ (φ' u) u)
    (hpos : ∀ u > 0, 0 < φ' u) (hmono : MonotoneOn φ' (Ioi 0)) (himg : φ '' Ioi 0 = Ioi 0) :
    ∃ ω : ℝ → ℝ≥0∞, Antitone ω ∧ ∀ F : ℝ → ℝ≥0∞,
      ∫⁻ u in Ioi 0, F (φ u) = ∫⁻ t in Ioi 0, F t * ω t := by
  have hsm : StrictMonoOn φ (Ioi 0) := by
    refine strictMonoOn_of_deriv_pos (convex_Ioi 0)
      (fun u hu ↦ (hd u hu).continuousAt.continuousWithinAt) fun u hu ↦ ?_
    rw [interior_Ioi] at hu
    rw [(hd u hu).deriv]
    exact hpos u hu
  classical
  have hex (t : ℝ) (ht : 0 < t) : ∃ u > 0, φ u = t := by
    have : t ∈ φ '' Ioi 0 := by rwa [himg]
    exact this
  choose! ψ hψ0 hψ using hex
  refine ⟨fun t ↦ if 0 < t then ENNReal.ofReal (φ' (ψ t))⁻¹ else ∞, fun a b hab ↦ ?_, fun F ↦ ?_⟩
  · by_cases ha : 0 < a
    swap
    · simp [ha]
    have hb : 0 < b := ha.trans_le hab
    simp only [ha, hb, ite_true]
    refine ENNReal.ofReal_le_ofReal (inv_anti₀ (hpos _ (hψ0 a ha)) ?_)
    refine hmono (hψ0 a ha) (hψ0 b hb) ((hsm.le_iff_le (hψ0 a ha) (hψ0 b hb)).mp ?_)
    rwa [hψ a ha, hψ b hb]
  · have h := lintegral_image_eq_lintegral_abs_deriv_mul measurableSet_Ioi
      (fun u hu ↦ (hd u hu).hasDerivWithinAt) hsm.injOn
      (fun t ↦ F t * if 0 < t then ENNReal.ofReal (φ' (ψ t))⁻¹ else ∞)
    rw [himg] at h
    rw [h]
    refine setLIntegral_congr_fun measurableSet_Ioi fun u hu ↦ ?_
    have hφ : 0 < φ u := by
      have : φ u ∈ φ '' Ioi 0 := mem_image_of_mem _ hu
      rwa [himg] at this
    have e : ψ (φ u) = u := hsm.injOn (hψ0 _ hφ) hu (hψ _ hφ)
    have h1 := hpos u hu
    simp only [hφ, ite_true, e, abs_of_pos h1]
    rw [mul_left_comm, ← ENNReal.ofReal_mul h1.le, mul_inv_cancel₀ h1.ne', ENNReal.ofReal_one,
      mul_one]

end Asymptotics.Uniform

end
