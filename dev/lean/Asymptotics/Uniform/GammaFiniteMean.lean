module

public import Asymptotics.Uniform.GammaFiniteLaw
public import Asymptotics.Uniform.GammaFiniteGrowth
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-! # The mean of a gamma sample at every sample size

The shape and the scale are both unknown and the truth can be any pair of positive numbers.

* `cost w` is the function `s` of the chapter, with derivative `shape w`. `cost_eq` is its closed
  form and `hasDerivAt_cost` its derivative.
* `LogRatioGrowth n` is **Lemma 1** of the chapter: `refVolume n w * exp (- (n - 1) * cost w)` is
  nondecreasing in `w > 0`, where `refVolume n w` is the volume of `{W ≤ w}` modulo translation.
  It is a statement about this concrete function. It is a hypothesis in this file.
  `logRatioGrowth` in `GammaFiniteLemma` proves it for every `n ≥ 2`.
* `stat_mean_eq`: the statistic of the mean is `2 n (s (W + H) - s W)` with `H = h (mean x / μ)`.
* `mean_tail_of_growth`: under `LogRatioGrowth n`, for every truth and every `c ≥ 0`,
  `P (D > c) ≤ exp (-c (n - 1) / (2 n))`.
* `mean_coverage_of_growth`: under `LogRatioGrowth n` the set of means with
  `D ≤ 2 log 20 n / (n - 1)` covers the true mean with probability at least `0.95`.

This is Step 2 of `dev/research/uniform-wilks/gamma-finite.md`.

## Deviations

* `mean_tail_of_growth` and `mean_coverage_of_growth` are conditional on Lemma 1 of the chapter.
  `finite_mean_tail` and `finite_mean_coverage` in `GammaFiniteLemma` remove the condition.
* The density of `H` is not computed. `lintegral_ratio` shows that it is a nonincreasing function
  times `exp (-n a x)`, by splitting at `mean x = μ` and changing variables on each side.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.GammaCorner

variable {n : ℕ}

/-! ## The function `s` -/

/-- The function `s` of the chapter: minus the maximum of the profile likelihood `prof w`. -/
@[expose] noncomputable def cost (w : ℝ) : ℝ := -prof w (shape w)

/-- The closed form `s w = - N (α (w))` with `N a = a ψ(a) - a - log Γ(a)`. -/
theorem cost_eq {w : ℝ} (hw : 0 < w) :
    cost w = -(shape w * digamma (shape w) - shape w - Real.log (Real.Gamma (shape w))) := by
  have h := scoreGap_shape hw
  rw [scoreGap] at h
  rw [cost, prof]
  linear_combination -shape w * h

theorem prof_le_neg_cost {w a : ℝ} (hw : 0 < w) (ha : 0 < a) : prof w a ≤ -cost w := by
  rw [cost, neg_neg]
  exact isMaxOn_prof hw ha

theorem cost_sub_le {v w : ℝ} (hv : 0 < v) (hw : 0 < w) :
    cost v - cost w ≤ (v - w) * shape w := by
  have h := prof_le_neg_cost hv (shape_pos hw)
  have e : prof v (shape w) = -cost w - shape w * (v - w) := by
    rw [cost, prof, prof]
    ring
  linarith

theorem le_cost_sub {v w : ℝ} (hv : 0 < v) (hw : 0 < w) :
    (v - w) * shape v ≤ cost v - cost w := by
  linarith [cost_sub_le hw hv]

theorem strictMonoOn_cost : StrictMonoOn cost (Ioi 0) := by
  intro w hw v hv hwv
  have h1 := le_cost_sub hv hw
  have h2 := mul_pos (sub_pos.mpr hwv) (shape_pos hv)
  linarith

theorem continuousAt_shape {w : ℝ} (hw : 0 < w) : ContinuousAt shape w := by
  have h1 : Tendsto (fun v ↦ (shape v)⁻¹) (𝓝 w) (𝓝 (shape w)⁻¹) := by
    refine tendsto_iff_norm_sub_tendsto_zero.mpr (squeeze_zero' (g := fun v ↦ 2 * |v - w|)
      (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_ ?_)
    · filter_upwards [Ioi_mem_nhds hw] with v hv
      have h := (abs_scoreGap_sub_bounds (shape_pos hv) (shape_pos hw)).1
      rw [scoreGap_shape hv, scoreGap_shape hw] at h
      rw [Real.norm_eq_abs]
      linarith
    · have : Continuous fun v : ℝ ↦ 2 * |v - w| := by fun_prop
      simpa using this.tendsto w
  simpa [ContinuousAt] using h1.inv₀ (inv_ne_zero (shape_pos hw).ne')

/-- `s' = α (w)`. -/
theorem hasDerivAt_cost {w : ℝ} (hw : 0 < w) : HasDerivAt cost (shape w) w := by
  rw [hasDerivAt_iff_tendsto_slope]
  have h1 : Tendsto (fun v ↦ |shape v - shape w|) (𝓝[≠] w) (𝓝 0) := by
    have h := ((continuousAt_shape hw).tendsto.sub_const (shape w)).abs
    rw [sub_self, abs_zero] at h
    exact h.mono_left nhdsWithin_le_nhds
  refine tendsto_iff_norm_sub_tendsto_zero.mpr (squeeze_zero'
    (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_ h1)
  filter_upwards [self_mem_nhdsWithin, nhdsWithin_le_nhds (Ioi_mem_nhds hw)] with v hne hv
  have hne' : v - w ≠ 0 := sub_ne_zero.mpr hne
  have h2 := cost_sub_le hv hw
  have h3 := le_cost_sub hv hw
  have e : slope cost w v - shape w = (cost v - cost w - (v - w) * shape w) / (v - w) := by
    rw [slope_def_field]
    field_simp
  rw [Real.norm_eq_abs, e, abs_div, div_le_iff₀ (abs_pos.mpr hne'), ← abs_mul,
    abs_of_nonpos (by linarith)]
  refine le_trans ?_ (neg_abs_le _ |> neg_le.mp |> le_trans le_rfl)
  linarith

theorem continuousOn_cost : ContinuousOn cost (Ioi 0) := fun _ hw ↦
  (hasDerivAt_cost hw).continuousAt.continuousWithinAt

@[fun_prop]
theorem measurable_cost : Measurable cost := by
  have h := measurable_shape
  have h2 := Real.measurable_Gamma
  unfold cost prof
  fun_prop

/-! ## Lemma 1 of the chapter as a hypothesis -/

/-- **Lemma 1 of the chapter.** For `w > 0` the volume of `{W ≤ w}` modulo translation, times
`exp (- (n - 1) s w)`, is nondecreasing. Here `s` is `cost`, with derivative `shape w = α (w)`.

This is a hypothesis of the theorems that use it. `logRatioGrowth`
in `GammaFiniteLemma` proves it for every `n ≥ 2`. -/
@[expose] def LogRatioGrowth (n : ℕ) : Prop :=
  MonotoneOn (fun w ↦ refVolume n w * Real.exp (-((n - 1) * cost w))) (Ioi 0)

theorem LogRatioGrowth.measure_le (h : LogRatioGrowth n) (hn : 0 < n) {w v : ℝ} (hw : 0 < w)
    (hwv : w ≤ v) : refMeasure n (Iic w) ≤
      ENNReal.ofReal (Real.exp (-((n - 1) * (cost v - cost w)))) * refMeasure n (Iic v) := by
  have h1 := h (show w ∈ Ioi 0 from hw) (show v ∈ Ioi 0 from hw.trans_le hwv) hwv
  simp only [refVolume_eq] at h1
  rw [← ENNReal.ofReal_toReal (refMeasure_Iic_ne_top hn w),
    ← ENNReal.ofReal_toReal (refMeasure_Iic_ne_top hn v), ← ENNReal.ofReal_mul (Real.exp_pos _).le]
  refine ENNReal.ofReal_le_ofReal ?_
  have h2 := mul_le_mul_of_nonneg_right h1 (Real.exp_pos ((n - 1) * cost w)).le
  rw [mul_assoc, mul_assoc, ← Real.exp_add, ← Real.exp_add, neg_add_cancel, Real.exp_zero,
    mul_one] at h2
  refine h2.trans_eq ?_
  rw [mul_comm]
  congr 2
  ring

/-! ## The joint law of `W` and `H` -/

/-- The loss `h` at `exp u`. -/
private noncomputable def g (u : ℝ) : ℝ := Real.exp u - 1 - u

private theorem image_Ioi {φ : ℝ → ℝ} (hc : Continuous φ) (h0 : φ 0 = 0)
    (hpos : ∀ u > 0, 0 < φ u) (ht : Tendsto φ atTop atTop) : φ '' Ioi 0 = Ioi 0 := by
  refine Subset.antisymm (image_subset_iff.mpr fun u hu ↦ hpos u hu) fun t (h : 0 < t) ↦ ?_
  obtain ⟨b, hb, hb0⟩ := ((ht.eventually_ge_atTop t).and (eventually_gt_atTop 0)).exists
  obtain ⟨u, hu, he⟩ := intermediate_value_Icc hb0.le hc.continuousOn
    (show t ∈ Icc (φ 0) (φ b) from ⟨by rw [h0]; exact h.le, hb⟩)
  refine ⟨u, lt_of_le_of_ne hu.1 fun h' ↦ ?_, he⟩
  rw [← h', h0] at he
  exact h.ne he

private theorem g_pos {u : ℝ} (hu : u ≠ 0) : 0 < g u := by
  have := Real.add_one_lt_exp hu
  unfold g
  linarith

/-- The image of Lebesgue measure under `exp u - 1 - u` has a nonincreasing density. -/
private theorem exists_density_g : ∃ ω : ℝ → ℝ≥0∞, Antitone ω ∧ ∀ F : ℝ → ℝ≥0∞, Measurable F →
    ∫⁻ u, F (g u) = ∫⁻ t in Ioi 0, F t * ω t := by
  have hcg : Continuous g := by unfold g; fun_prop
  have hd (u : ℝ) : HasDerivAt g (Real.exp u - 1) u :=
    ((Real.hasDerivAt_exp u).sub_const 1).sub (hasDerivAt_id u)
  obtain ⟨ω₁, h1, hF1⟩ := exists_antitone_density (φ := g) (φ' := fun u ↦ Real.exp u - 1)
    (fun u _ ↦ hd u) (fun u hu ↦ by simpa using hu)
    (fun u _ v _ huv ↦ by simpa using huv)
    (image_Ioi hcg (by simp [g]) (fun u hu ↦ g_pos hu.ne') (by
      refine tendsto_atTop_mono' _ ?_ (tendsto_id.atTop_div_const (show (0 : ℝ) < 2 by norm_num)
        |>.atTop_add (tendsto_const_nhds (x := (-1 : ℝ))))
      filter_upwards [eventually_ge_atTop 2] with u hu
      have := Real.quadratic_le_exp_of_nonneg (show 0 ≤ u by linarith)
      simp only [g, id]
      nlinarith))
  obtain ⟨ω₂, h2, hF2⟩ := exists_antitone_density (φ := fun u ↦ g (-u))
    (φ' := fun u ↦ 1 - Real.exp (-u))
    (fun u _ ↦ by
      refine ((hd (-u)).comp u (hasDerivAt_neg u)).congr_deriv ?_
      ring)
    (fun u hu ↦ by simpa using hu)
    (fun u _ v _ huv ↦ by
      have := Real.exp_le_exp.mpr (neg_le_neg huv)
      change 1 - _ ≤ 1 - _
      linarith)
    (image_Ioi (hcg.comp continuous_neg) (by simp [g])
      (fun u hu ↦ g_pos (neg_ne_zero.mpr hu.ne')) (by
      refine tendsto_atTop_mono (fun u ↦ ?_) (tendsto_id.atTop_add (tendsto_const_nhds
        (x := (-1 : ℝ))))
      have := Real.exp_pos (-u)
      simp only [g, id]
      linarith))
  refine ⟨fun t ↦ ω₁ t + ω₂ t, h1.add h2, fun F hF ↦ ?_⟩
  simp only [mul_add]
  rw [lintegral_add_left (by have := h1.measurable; fun_prop), ← hF1, ← hF2,
    ← lintegral_add_compl _ (measurableSet_Ioi (a := (0 : ℝ))), compl_Ioi]
  congr 1
  rw [← setLIntegral_congr Iio_ae_eq_Iic, ← lintegral_indicator measurableSet_Iio,
    ← lintegral_indicator measurableSet_Ioi, ← lintegral_neg_eq_self]
  refine lintegral_congr fun u ↦ ?_
  simp [indicator]

/-- **The joint law of `W` and `H = h (mean x / μ)`.** For shape `a` it is proportional to
`exp (- n a (w + t)) ω t refMeasure (dw) dt` with a nonincreasing function `ω`. -/
theorem lintegral_ratio (hn : 0 < n) (p : Truth) : ∃ (C : ℝ≥0∞) (ω : ℝ → ℝ≥0∞), Antitone ω ∧
    ∀ F : ℝ × ℝ → ℝ≥0∞, Measurable F →
      ∫⁻ x, F (logRatio x, h (ratio p x)) ∂sampleLaw n p =
        C * ∫⁻ w, (∫⁻ t in Ioi 0, F (w, t) *
          (ENNReal.ofReal (Real.exp (-(n * p.1.1 * (w + t)))) * ω t)) ∂refMeasure n := by
  obtain ⟨C, -, hC⟩ := lintegral_sample hn p
  obtain ⟨ω, hω, hF⟩ := exists_density_g
  have hμ := mul_pos p.shape_pos p.scale_pos
  set L := Real.log (p.1.1 * p.1.2) with hL
  set l := n * p.1.1 with hl
  refine ⟨C * ENNReal.ofReal (Real.exp (l * L - l)), ω, hω, fun F hFm ↦ ?_⟩
  have hgm : Measurable g := by unfold g; fun_prop
  have h1 : ∫⁻ x, F (logRatio x, h (ratio p x)) ∂sampleLaw n p =
      ∫⁻ x, (fun q : ℝ × ℝ ↦ F (q.1, g (q.2 - L))) (logRatio x, Real.log (avg x))
        ∂sampleLaw n p := by
    refine lintegral_congr_ae ?_
    filter_upwards [ae_pos n p] with x hx
    have hr := ratio_pos p hn hx
    have e : Real.log (avg x) - L = Real.log (ratio p x) := by
      rw [ratio, Real.log_div (avg_pos hn hx).ne' hμ.ne']
    simp only [e, g, h, Real.exp_log hr]
  have hωm := hω.measurable
  rw [h1, hC (fun q ↦ F (q.1, g (q.2 - L))) (by fun_prop), mul_assoc]
  congr 1
  rw [← lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
  refine lintegral_congr fun w ↦ ?_
  rw [← lintegral_add_right_eq_self _ L]
  have h2 := hF (fun t ↦ F (w, t) * ENNReal.ofReal (Real.exp (-(l * (w + t))))) (by fun_prop)
  simp only [mul_assoc] at h2
  rw [← h2, ← lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
  refine lintegral_congr fun u ↦ ?_
  simp only [add_sub_cancel_right]
  rw [mul_left_comm, ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
  congr 3
  have e : Real.exp (u + L) = Real.exp u * (p.1.1 * p.1.2) := by
    rw [Real.exp_add, hL, Real.exp_log hμ]
  have e2 : (n : ℝ) * p.1.2⁻¹ * (Real.exp u * (p.1.1 * p.1.2)) = l * Real.exp u := by
    have := p.scale_pos.ne'
    rw [hl]
    field_simp
  rw [e, e2, g]
  ring

/-! ## The statistic of the mean -/

/-- **The statistic of the mean** is `2 n (s (W + H) - s W)`. -/
theorem stat_mean_eq (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) : stat (fun q ↦ q.1 * q.2) n p x = ENNReal.ofReal
      (2 * n * (cost (logRatio x + h (ratio p x)) - cost (logRatio x))) := by
  have hμ := mul_pos p.shape_pos p.scale_pos
  have hH := h_nonneg (ratio_pos p hn hx)
  have hV : 0 < logRatio x + h (ratio p x) := by linarith
  have hl (q : ℝ × ℝ) (hq : q.1 * q.2 = p.1.1 * p.1.2) :
      loss x q = -cost (logRatio x) - prof (logRatio x + h (ratio p x)) q.1 := by
    rw [loss, hq, cost]
    change _ + q.1 * h (ratio p x) = _
    unfold prof
    ring
  refine le_antisymm ?_ (le_stat _ p hn hx hw fun q hq hφ ↦ ?_)
  · have hs := shape_pos hV
    have e : shape (logRatio x + h (ratio p x)) *
        (p.1.1 * p.1.2 / shape (logRatio x + h (ratio p x))) = p.1.1 * p.1.2 :=
      mul_div_cancel₀ _ hs.ne'
    refine (stat_le (fun q ↦ q.1 * q.2) p hn hx hw (q := (shape (logRatio x + h (ratio p x)),
      p.1.1 * p.1.2 / shape (logRatio x + h (ratio p x)))) ⟨hs, div_pos hμ hs⟩ e).trans_eq ?_
    rw [hl _ e]
    change ENNReal.ofReal (2 * n * (-cost (logRatio x) - prof _ (shape _))) = _
    congr 2
    rw [cost, cost]
    ring
  · rw [hl q hφ]
    have h1 := prof_le_neg_cost hV hq.1
    exact mul_le_mul_of_nonneg_left (by linarith) (by positivity)

/-- **The mean at every sample size, from Lemma 1.** Assume `LogRatioGrowth n`, Lemma 1 of the
chapter. Then for every truth and every `c ≥ 0`, `P (D > c) ≤ exp (-c (n - 1) / (2 n))`. -/
theorem mean_tail_of_growth (hg : LogRatioGrowth n) (hn : 2 ≤ n) (p : Truth) {c : ℝ}
    (hc : 0 ≤ c) :
    sampleLaw n p {x | ENNReal.ofReal c < stat (fun q ↦ q.1 * q.2) n p x} ≤
      ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) := by
  have hn0 : 0 < n := by omega
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn0
  have hn1 : (0 : ℝ) ≤ n - 1 := by
    have : (1 : ℝ) ≤ n := by exact_mod_cast hn0
    linarith
  obtain ⟨C, ω, hω, hC⟩ := lintegral_ratio hn0 p
  set d := c / (2 * n) with hd
  have hd0 : 0 ≤ d := by positivity
  set S : Set (ℝ × ℝ) := {q | 0 < q.1 ∧ d < cost (q.1 + q.2) - cost q.1} with hS
  have hSm : MeasurableSet S := (measurableSet_lt measurable_const measurable_fst).inter
    (measurableSet_lt (f := fun _ ↦ d) (g := fun q : ℝ × ℝ ↦ cost (q.1 + q.2) - cost q.1)
      measurable_const (by fun_prop))
  have h1 : sampleLaw n p {x | ENNReal.ofReal c < stat (fun q ↦ q.1 * q.2) n p x} ≤
      ∫⁻ x, S.indicator (fun _ ↦ 1) (logRatio x, h (ratio p x)) ∂sampleLaw n p := by
    have hm : MeasurableSet {x : Fin n → ℝ | (logRatio x, h (ratio p x)) ∈ S} :=
      (measurable_logRatio.prodMk (measurable_h.comp (measurable_ratio p))) hSm
    have e : ∫⁻ x, S.indicator (fun _ ↦ (1 : ℝ≥0∞)) (logRatio x, h (ratio p x)) ∂sampleLaw n p =
        sampleLaw n p {x : Fin n → ℝ | (logRatio x, h (ratio p x)) ∈ S} := by
      rw [← lintegral_indicator_one hm]
      rfl
    rw [e]
    refine measure_mono_ae ?_
    filter_upwards [ae_sample p hn] with x hx (h2 : _ < _)
    rw [stat_mean_eq p hn0 hx.1 hx.2, ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc] at h2
    refine ⟨hx.2, ?_⟩
    change c / (2 * n) < _
    rwa [div_lt_iff₀ (by positivity), mul_comm]
  have hrestr : (refMeasure n).restrict (Ioi 0) = refMeasure n := by
    refine Measure.restrict_eq_self_of_ae_mem ?_
    have := refMeasure_Iic_zero hn
    rw [ae_iff]
    simpa [Iic] using this
  have h2 := hC (fun _ ↦ 1) measurable_const
  rw [lintegral_one, measure_univ] at h2
  simp only [one_mul] at h2
  have h3 := growth_tail (ν := refMeasure n) (s := cost) hn1 hd0 measurable_cost
    continuousOn_cost strictMonoOn_cost (refMeasure_Iic_zero hn) (refMeasure_Iic_ne_top hn0)
    (fun w v hw hwv ↦ hg.measure_le hn0 hw hwv) hω
    (E := fun v ↦ ENNReal.ofReal (Real.exp (-(n * p.1.1 * v)))) (by fun_prop)
  rw [hrestr] at h3
  refine h1.trans ?_
  rw [hC _ (measurable_const.indicator hSm)]
  calc _ ≤ C * ∫⁻ w, (∫⁻ t in Ioi 0, {t | d < cost (w + t) - cost w}.indicator
        (fun t ↦ ENNReal.ofReal (Real.exp (-(n * p.1.1 * (w + t))))) t * ω t) ∂refMeasure n := by
        refine mul_le_mul_right (lintegral_mono fun w ↦ lintegral_mono fun t ↦ ?_) C
        by_cases h4 : (w, t) ∈ S
        · have h5 : t ∈ {t | d < cost (w + t) - cost w} := h4.2
          simp only [indicator_of_mem h4, indicator_of_mem h5, one_mul, le_refl]
        · simp [indicator_of_notMem h4]
    _ ≤ C * (ENNReal.ofReal (Real.exp (-((n - 1) * d))) * _) := by gcongr
    _ = ENNReal.ofReal (Real.exp (-((n - 1) * d))) := by rw [mul_left_comm, ← h2, mul_one]
    _ = _ := by
      congr 2
      rw [hd]
      ring

/-! ## Coverage -/

/-- The cutoff `2 log 20 n / (n - 1)` of the chapter. -/
@[expose] noncomputable def finiteCutoff (n : ℕ) : ℝ := 2 * Real.log 20 * (n / (n - 1))

/-- The set of values of `φ` that the likelihood ratio statistic does not reject at cutoff `c`. -/
@[expose] noncomputable def wilksSet (φ : ℝ × ℝ → ℝ) (c : ℝ) (x : Fin n → ℝ) : Set ℝ :=
  {t | lrStat (logLike x) domain {q ∈ domain | φ q = t} ≤ ENNReal.ofReal c}

theorem finiteCutoff_level (hn : 2 ≤ n) :
    Real.exp (-finiteCutoff n * (n - 1) / (2 * n)) = 1 / 20 := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  have h1 : (n : ℝ) - 1 ≠ 0 := by linarith
  have e : -finiteCutoff n * (n - 1) / (2 * n) = -Real.log 20 := by
    rw [finiteCutoff]
    field_simp
  rw [e, Real.exp_neg, Real.exp_log (by norm_num), one_div]

theorem finiteCutoff_pos (hn : 2 ≤ n) : 0 < finiteCutoff n := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  have h1 : 0 < (n : ℝ) - 1 := by linarith
  have := Real.log_pos (show (1 : ℝ) < 20 by norm_num)
  unfold finiteCutoff
  positivity

/-- A bound for the rejection probability at the cutoff gives coverage. -/
theorem coverage_of_tail {φ : ℝ × ℝ → ℝ} {p : Truth} {c : ℝ}
    (h : sampleLaw n p {x | ENNReal.ofReal c < stat φ n p x} ≤ ENNReal.ofReal (1 / 20)) :
    0.95 ≤ (sampleLaw n p).real {x | φ p.1 ∈ wilksSet φ c x} := by
  have hm : NullMeasurableSet {x | ENNReal.ofReal c < stat φ n p x} (sampleLaw n p) :=
    nullMeasurableSet_lt (f := fun _ ↦ ENNReal.ofReal c) aemeasurable_const
      (aemeasurable_stat φ n p)
  have e : {x | φ p.1 ∈ wilksSet φ c x} = {x | ENNReal.ofReal c < stat φ n p x}ᶜ := by
    ext x
    exact (not_lt (a := ENNReal.ofReal c) (b := stat φ n p x)).symm
  have h1 : (sampleLaw n p).real {x | ENNReal.ofReal c < stat φ n p x} ≤ 1 / 20 :=
    ENNReal.toReal_le_of_le_ofReal (by norm_num) h
  rw [e, probReal_compl_eq_one_sub₀ hm]
  norm_num at h1 ⊢
  linarith

/-- **Coverage for the mean at every sample size, from Lemma 1.** Assume `LogRatioGrowth n`, Lemma 1
of the chapter. Then the set of means with `D ≤ 2 log 20 n / (n - 1)` contains the true mean with
probability at least `0.95`, for every truth. -/
theorem mean_coverage_of_growth (hg : LogRatioGrowth n) (hn : 2 ≤ n) (p : Truth) :
    0.95 ≤ (sampleLaw n p).real
      {x | p.1.1 * p.1.2 ∈ wilksSet (fun q ↦ q.1 * q.2) (finiteCutoff n) x} := by
  refine coverage_of_tail (φ := fun q ↦ q.1 * q.2) ?_
  rw [← finiteCutoff_level hn]
  exact mean_tail_of_growth hg hn p (finiteCutoff_pos hn).le

end Asymptotics.Uniform.GammaCorner

end
