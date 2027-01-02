module

public import Asymptotics.Uniform.GammaMoments
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-! # The uniform likelihood ratio cutoff for the mean of a gamma sample

The shape and the scale are both unknown and the truth can be any pair of positive numbers.

* `mean_tail`: for every `n ≥ 2`, every truth and every `c ≥ 0`, the statistic of the mean satisfies
  `P (D > c) ≤ exp (-c / 2) + c √(1 / n + 1 / n²)`.
* `valid_mean`: `2 log 20` is a uniformly valid cutoff at level `0.05`.
* `cStar_mean`: `2 log 20` is the sharp uniform cutoff at level `0.05`.

For the lower half, `eventually_lt_corner` shows that along truths with `n α → 0` the known-shape
statistic `2 n α h r` keeps the tail `exp (-c / 2)` in the limit, while the fitted shape is
consistent on the relative scale. The same lemma serves the scale.

This is Step 3 of `dev/research/uniform-wilks/gamma.md`.

## Deviations

The chapter obtains the limit `χ²₂` as `n α → 0`. Only the lower bound for its tail is proved, which
is what the sharpness needs. The upper bound holds at every sample size by `gamma_tail`.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform

/-- A valid cutoff with no valid cutoff below it is `cStar`. -/
theorem cStar_eq_of_valid {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {Θ : ℕ → Type*}
    {P : ∀ n, Θ n → Measure (Ω n)} [∀ n θ, IsProbabilityMeasure (P n θ)]
    {D : ∀ n, Θ n → Ω n → ℝ≥0∞} {α c : ℝ≥0∞} (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ))
    (hv : Valid P D α c) (hn : ∀ b < c, ¬ Valid P D α b) : cStar P D α = c := by
  refine le_antisymm (not_lt.mp fun h ↦ not_valid_of_lt_cStar h hv) (not_lt.mp fun h ↦ ?_)
  obtain ⟨b, hb, hbc⟩ := exists_between h
  exact hn b hbc (valid_of_cStar_lt hD hb)

/-- One sequence of truths with rejection probability above `α` in the limit refutes a cutoff. -/
theorem not_valid_of_eventually {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {Θ : ℕ → Type*}
    {P : ∀ n, Θ n → Measure (Ω n)} {D : ∀ n, Θ n → Ω n → ℝ≥0∞} {α b c : ℝ≥0∞} (θ : ∀ n, Θ n)
    (hb : α < b) (h : ∀ᶠ n in atTop, b ≤ P n (θ n) {ω | c < D n (θ n) ω}) : ¬ Valid P D α c := by
  intro hv
  have h1 := valid_iff_forall_subseq.mp hv id θ strictMono_id
  have h2 : b ≤ limsup (fun n ↦ P n (θ n) {ω | c < D n (θ n) ω}) atTop :=
    (le_liminf_of_le (by isBoundedDefault) h).trans liminf_le_limsup
  exact (hb.trans_le (h2.trans h1)).false

namespace GammaCorner

variable {n : ℕ}

/-! ## The bound at every sample size -/

/-- The known-shape statistic against an independent random cutoff. -/
private theorem measure_lt_mul_le {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {V R : Ω → ℝ} (hV : Measurable V) (hR : Measurable R) {l : ℝ}
    (hl : 0 < l) (hind : IndepFun V R P) (hlaw : P.map R = gammaMeasure l l) (c : ℝ) :
    P {ω | c * V ω < 2 * l * h (R ω)} ≤ ∫⁻ ω, ENNReal.ofReal (Real.exp (-(c * V ω) / 2)) ∂P := by
  have hp := isProbabilityMeasure_gammaMeasure hl hl
  have hs : MeasurableSet {z : ℝ × ℝ | c * z.1 < 2 * l * h z.2} :=
    measurableSet_lt (by fun_prop) (by fun_prop)
  have h1 : P {ω | c * V ω < 2 * l * h (R ω)} =
      (P.map fun ω ↦ (V ω, R ω)) {z : ℝ × ℝ | c * z.1 < 2 * l * h z.2} := by
    rw [Measure.map_apply (by fun_prop) hs]
    rfl
  have : IsProbabilityMeasure (P.map V) :=
    (Measure.isProbabilityMeasure_map_iff hV.aemeasurable).mpr inferInstance
  rw [h1, hind.map_prod_eq_prod_map_map hV.aemeasurable hR.aemeasurable, hlaw,
    Measure.prod_apply hs, lintegral_map (measurable_measure_prodMk_left hs) hV]
  exact lintegral_mono fun ω ↦ gamma_tail hl (c * V ω)

/-- The fitted shape turns the statistic of the mean into the known-shape statistic. -/
private theorem stat_mean_le (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) :
    stat (fun q ↦ q.1 * q.2) n p x ≤
      ENNReal.ofReal (2 * n * (shape (logRatio x) * h (ratio p x))) := by
  have hs := shape_pos hw
  have hμ := mul_pos p.shape_pos p.scale_pos
  have e : shape (logRatio x) * (p.1.1 * p.1.2 / shape (logRatio x)) = p.1.1 * p.1.2 :=
    mul_div_cancel₀ _ hs.ne'
  refine (stat_le (fun q ↦ q.1 * q.2) p hn hx hw
    (q := (shape (logRatio x), p.1.1 * p.1.2 / shape (logRatio x))) ⟨hs, div_pos hμ hs⟩
    e).trans_eq ?_
  simp only [loss, e, sub_self, zero_add, ratio]

/-- **The bound for the mean at every sample size.** -/
theorem mean_tail (p : Truth) (hn : 2 ≤ n) {c : ℝ} (hc : 0 ≤ c) :
    sampleLaw n p {x | ENNReal.ofReal c < stat (fun q ↦ q.1 * q.2) n p x} ≤
      ENNReal.ofReal (Real.exp (-c / 2) + c * √(1 / n + 1 / (n : ℝ) ^ 2)) := by
  have hn0 : 0 < n := by omega
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn0
  have hα := p.shape_pos
  set V : (Fin n → ℝ) → ℝ := fun x ↦ p.1.1 / shape (logRatio x) with hVdef
  have hV : Measurable V := by fun_prop
  have hind : IndepFun V (ratio p) (sampleLaw n p) :=
    (indepFun_logRatio_ratio p).comp (φ := fun w ↦ p.1.1 / shape w) (by fun_prop) measurable_id
  have hi : Integrable (fun x ↦ |V x - 1|) (sampleLaw n p) :=
    ((memLp_inv_shape p hn).integrable (by norm_num)).abs
  calc sampleLaw n p {x | ENNReal.ofReal c < stat (fun q ↦ q.1 * q.2) n p x}
      ≤ sampleLaw n p {x | c * V x < 2 * (n * p.1.1) * h (ratio p x)} := by
        refine measure_mono_ae ?_
        filter_upwards [ae_sample p hn] with x hx h1
        have hs := shape_pos hx.2
        have h2 := (ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc).mp
          (h1.trans_le (stat_mean_le p hn0 hx.1 hx.2))
        change c * V x < _
        simp only [hVdef]
        rw [mul_div_assoc', div_lt_iff₀ hs]
        calc c * p.1.1 < 2 * n * (shape (logRatio x) * h (ratio p x)) * p.1.1 := by gcongr
          _ = _ := by ring
    _ ≤ ∫⁻ x, ENNReal.ofReal (Real.exp (-(c * V x) / 2)) ∂sampleLaw n p :=
        measure_lt_mul_le hV (by fun_prop) (mul_pos hn' hα) hind (map_ratio p hn0) c
    _ ≤ ∫⁻ x, ENNReal.ofReal (Real.exp (-c / 2) + c / 2 * |V x - 1|) ∂sampleLaw n p := by
        refine lintegral_mono_ae ?_
        filter_upwards [ae_sample p hn] with x hx
        have hv : 0 < V x := div_pos hα (shape_pos hx.2)
        refine ENNReal.ofReal_le_ofReal ?_
        rcases le_total 1 (V x) with h1 | h1
        · have h2 : Real.exp (-(c * V x) / 2) ≤ Real.exp (-c / 2) :=
            Real.exp_le_exp.mpr (by nlinarith)
          have : 0 ≤ c / 2 * |V x - 1| := by positivity
          linarith
        · -- On `V < 1` the exponential loses at most the exponent.
          have h2 := Real.add_one_le_exp (-(c / 2 * (1 - V x)))
          have h3 : Real.exp (-(c * V x) / 2) * Real.exp (-(c / 2 * (1 - V x))) =
              Real.exp (-c / 2) := by
            rw [← Real.exp_add]
            congr 1
            ring
          have h4 : Real.exp (-(c * V x) / 2) ≤ 1 :=
            Real.exp_le_one_iff.mpr (by nlinarith [mul_nonneg hc hv.le])
          have h5 : 0 ≤ c / 2 * (1 - V x) := mul_nonneg (by positivity) (by linarith)
          rw [abs_of_nonpos (by linarith)]
          nlinarith [Real.exp_pos (-(c * V x) / 2)]
    _ = ENNReal.ofReal (∫ x, (Real.exp (-c / 2) + c / 2 * |V x - 1|) ∂sampleLaw n p) :=
        (ofReal_integral_eq_lintegral_ofReal ((integrable_const _).add (hi.const_mul _))
          (ae_of_all _ fun x ↦ show 0 ≤ Real.exp (-c / 2) + c / 2 * |V x - 1| by positivity)).symm
    _ ≤ _ := by
        refine ENNReal.ofReal_le_ofReal ?_
        rw [integral_add (integrable_const _) (hi.const_mul _), integral_const, probReal_univ,
          one_smul, integral_const_mul]
        have := mul_le_mul_of_nonneg_left (integral_abs_inv_shape_le p hn)
          (by positivity : 0 ≤ c / 2)
        linarith

theorem tendsto_moment_bound :
    Tendsto (fun n : ℕ ↦ 1 / (n : ℝ) + 1 / (n : ℝ) ^ 2) atTop (𝓝 0) := by
  have h := tendsto_one_div_atTop_nhds_zero_nat (𝕜 := ℝ)
  have h2 := h.add (h.pow 2)
  simpa [div_pow] using h2

private theorem level_eq : ENNReal.ofReal (Real.exp (-(2 * Real.log 20) / 2)) = 20⁻¹ := by
  rw [show -(2 * Real.log 20) / 2 = -Real.log 20 by ring, Real.exp_neg,
    Real.exp_log (by norm_num), ENNReal.ofReal_inv_of_pos (by norm_num)]
  norm_num

private theorem two_log_pos : 0 < 2 * Real.log 20 := by
  have := Real.log_pos (show (1 : ℝ) < 20 by norm_num)
  positivity

/-- The cutoff `2 log 20 = 5.99` for the mean is uniformly valid at level `0.05`. -/
theorem valid_mean : Valid sampleLaw (stat fun q ↦ q.1 * q.2) 20⁻¹
    (ENNReal.ofReal (2 * Real.log 20)) := by
  have hc := two_log_pos.le
  have hlim : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (Real.exp (-(2 * Real.log 20) / 2) +
      2 * Real.log 20 * √(1 / n + 1 / (n : ℝ) ^ 2))) atTop (𝓝 20⁻¹) := by
    rw [← level_eq]
    refine ENNReal.tendsto_ofReal ?_
    have h1 := (Real.continuous_sqrt.tendsto 0).comp tendsto_moment_bound
    simpa using (h1.const_mul (2 * Real.log 20)).const_add (Real.exp (-(2 * Real.log 20) / 2))
  rw [Valid, ← hlim.limsup_eq]
  refine limsup_le_limsup ?_
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact iSup_le fun p ↦ mean_tail p hn hc

/-! ## The corner `n α → 0` -/

/-- A lower bound for the lower tail of `r`. The factor tends to one with `l`. -/
private theorem le_gamma_tail {l c : ℝ} (hl : 0 < l) (hc : 0 ≤ c) :
    ENNReal.ofReal (Real.exp (l * Real.log l - 2 * l) / Real.Gamma (l + 1) *
      Real.exp (-c / 2)) ≤ gammaMeasure l l (Ioc 0 (Real.exp (-1 - c / (2 * l)))) := by
  set s := Real.exp (-1 - c / (2 * l)) with hs
  have hs0 : 0 < s := Real.exp_pos _
  have hs1 : s ≤ 1 := Real.exp_le_one_iff.mpr (by
    have : 0 ≤ c / (2 * l) := by positivity
    linarith)
  have hG := Real.Gamma_pos_of_pos hl
  rw [gammaMeasure, withDensity_apply _ measurableSet_Ioc]
  have hi : IntegrableOn (fun r : ℝ ↦ r ^ (l - 1)) (Ioc 0 s) := by
    rw [← intervalIntegrable_iff_integrableOn_Ioc_of_le hs0.le]
    exact intervalIntegral.intervalIntegrable_rpow' (by linarith)
  have hint : ∫ r in Ioc 0 s, l ^ l / Real.Gamma l * Real.exp (-l) * r ^ (l - 1) =
      Real.exp (l * Real.log l - 2 * l) / Real.Gamma (l + 1) * Real.exp (-c / 2) := by
    rw [integral_const_mul, ← intervalIntegral.integral_of_le hs0.le,
      integral_rpow (.inl (by linarith)), sub_add_cancel, Real.zero_rpow hl.ne', sub_zero,
      Real.Gamma_add_one hl.ne', hs, ← Real.exp_mul, Real.rpow_def_of_pos hl]
    have e : Real.exp (Real.log l * l) * Real.exp (-l) *
        Real.exp ((-1 - c / (2 * l)) * l) =
        Real.exp (l * Real.log l - 2 * l) * Real.exp (-c / 2) := by
      rw [← Real.exp_add, ← Real.exp_add, ← Real.exp_add]
      congr 1
      field_simp
      ring
    generalize Real.exp (Real.log l * l) = A at e ⊢
    generalize Real.exp (-l) = B at e ⊢
    generalize Real.exp ((-1 - c / (2 * l)) * l) = C at e ⊢
    generalize Real.exp (l * Real.log l - 2 * l) = E at e ⊢
    generalize Real.exp (-c / 2) = F at e ⊢
    field_simp
    linear_combination e
  rw [← hint, ofReal_integral_eq_lintegral_ofReal (hi.const_mul _)]
  · refine setLIntegral_mono' measurableSet_Ioc fun r hr ↦ ?_
    rw [gammaPDF_of_nonneg hr.1.le]
    refine ENNReal.ofReal_le_ofReal ?_
    have h1 : Real.exp (-l) ≤ Real.exp (-(l * r)) :=
      Real.exp_le_exp.mpr (by nlinarith [hr.2.trans hs1])
    have h2 := Real.rpow_nonneg hr.1.le (l - 1)
    have h3 : 0 ≤ l ^ l / Real.Gamma l := by positivity
    calc _ = l ^ l / Real.Gamma l * r ^ (l - 1) * Real.exp (-l) := by ring
      _ ≤ _ := by gcongr
  · filter_upwards [ae_restrict_mem measurableSet_Ioc] with r hr
    have h2 := Real.rpow_nonneg hr.1.le (l - 1)
    positivity

private theorem tendsto_corner_factor :
    Tendsto (fun l : ℝ ↦ Real.exp (l * Real.log l - 2 * l) / Real.Gamma (l + 1)) (𝓝 0) (𝓝 1) := by
  have h1 : Tendsto (fun l : ℝ ↦ Real.exp (l * Real.log l - 2 * l)) (𝓝 0) (𝓝 1) := by
    have hc : Continuous fun l : ℝ ↦ Real.exp (l * Real.log l - 2 * l) :=
      Real.continuous_exp.comp (Real.continuous_mul_log.sub (by fun_prop))
    simpa using hc.tendsto 0
  have h2 : Tendsto (fun l : ℝ ↦ Real.Gamma (l + 1)) (𝓝 0) (𝓝 1) := by
    have h3 : ContinuousAt (fun l : ℝ ↦ Real.Gamma (l + 1)) 0 := by
      refine ContinuousAt.comp (g := Real.Gamma) ?_ (by fun_prop)
      rw [zero_add]
      exact (Real.hasDerivAt_Gamma_of_pos one_pos).continuousAt
    simpa [ContinuousAt] using h3
  have h3 := h1.div h2 one_ne_zero
  rw [div_one] at h3
  exact h3

/-- **The corner.** Along truths with `n α → 0` the sample mean over the true mean is below
`exp (-1 - c / (2 n α))` with probability at least `exp (-c / 2)` in the limit, while the fitted
shape is relatively consistent. -/
theorem eventually_lt_corner_ratio {p : ℕ → Truth}
    (hp : Tendsto (fun n : ℕ ↦ n * (p n).1.1) atTop (𝓝 0)) {c η : ℝ} (hc : 0 ≤ c) (hη : 0 < η)
    {b : ℝ≥0∞} (hb : b < ENNReal.ofReal (Real.exp (-c / 2))) :
    ∀ᶠ n in atTop, b < sampleLaw n (p n)
      {x | ratio (p n) x ∈ Ioc 0 (Real.exp (-1 - c / (2 * (n * (p n).1.1)))) ∧
      |(p n).1.1 / shape (logRatio x) - 1| < η} := by
  have h1 : Tendsto (fun n : ℕ ↦ ENNReal.ofReal
      (Real.exp (n * (p n).1.1 * Real.log (n * (p n).1.1) - 2 * (n * (p n).1.1)) /
        Real.Gamma (n * (p n).1.1 + 1) * Real.exp (-c / 2)) -
      ENNReal.ofReal (4 * (1 / n + 1 / (n : ℝ) ^ 2) / η ^ 2)) atTop
      (𝓝 (ENNReal.ofReal (Real.exp (-c / 2)))) := by
    have h2 := ENNReal.tendsto_ofReal
      ((tendsto_corner_factor.comp hp).mul_const (Real.exp (-c / 2)))
    have h3 := ENNReal.tendsto_ofReal ((tendsto_moment_bound.const_mul 4).div_const (η ^ 2))
    rw [one_mul] at h2
    rw [mul_zero, zero_div, ENNReal.ofReal_zero] at h3
    simpa using ENNReal.Tendsto.sub h2 h3 (.inr ENNReal.zero_ne_top)
  filter_upwards [h1.eventually_const_lt hb, eventually_ge_atTop 2] with n h2 hn
  refine h2.trans_le ?_
  have hn' : (0 : ℝ) < n := by exact_mod_cast (show 0 < n by omega)
  have hl : 0 < n * (p n).1.1 := mul_pos hn' (p n).shape_pos
  have h3 := le_gamma_tail hl hc
  rw [← map_ratio (p n) (show 0 < n by omega),
    Measure.map_apply (by fun_prop) measurableSet_Ioc] at h3
  refine (tsub_le_tsub h3 (measure_inv_shape_le (p n) hn hη)).trans ?_
  refine (le_measure_sdiff).trans (measure_mono fun x hx ↦ ?_)
  exact ⟨hx.1, not_le.mp hx.2⟩

/-- On the same event the known-shape statistic exceeds `c`. -/
theorem eventually_lt_corner {p : ℕ → Truth}
    (hp : Tendsto (fun n : ℕ ↦ n * (p n).1.1) atTop (𝓝 0)) {c η : ℝ} (hc : 0 ≤ c) (hη : 0 < η)
    {b : ℝ≥0∞} (hb : b < ENNReal.ofReal (Real.exp (-c / 2))) :
    ∀ᶠ n in atTop, b < sampleLaw n (p n) {x | c < 2 * (n * (p n).1.1) * h (ratio (p n) x) ∧
      |(p n).1.1 / shape (logRatio x) - 1| < η} := by
  filter_upwards [eventually_lt_corner_ratio hp hc hη hb, eventually_gt_atTop 0] with n h1 hn
  refine h1.trans_le (measure_mono fun x ⟨hx, h2⟩ ↦ ⟨?_, h2⟩)
  have hl : 0 < n * (p n).1.1 := mul_pos (by exact_mod_cast hn) (p n).shape_pos
  have h3 := Real.log_le_log hx.1 hx.2
  rw [Real.log_exp] at h3
  have h4 : c / (2 * (n * (p n).1.1)) < h (ratio (p n) x) := by
    have := hx.1
    unfold h
    linarith
  rw [div_lt_iff₀ (by positivity)] at h4
  linarith

/-- Truths in the corner. -/
@[expose] noncomputable def cornerTruth (n : ℕ) : Truth :=
  ⟨((((n : ℝ) + 1) ^ 2)⁻¹, 1), show (0 : ℝ) < _ by positivity, one_pos⟩

theorem tendsto_cornerTruth : Tendsto (fun n : ℕ ↦ n * (cornerTruth n).1.1) atTop (𝓝 0) := by
  refine squeeze_zero (fun n ↦ ?_) (fun n ↦ ?_) (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ))
  · have := (cornerTruth n).shape_pos
    positivity
  · simp only [cornerTruth]
    field_simp
    nlinarith [Nat.cast_nonneg (α := ℝ) n]

/-- A lower bound for the statistic of the mean. -/
private theorem le_stat_mean (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {a : ℝ} (ha : 0 ≤ a)
    (h1 : a ≤ 2 * n * (shape (logRatio x) * h (ratio p x))) :
    ENNReal.ofReal (n * Real.log (1 + a / n)) ≤ stat (fun q ↦ q.1 * q.2) n p x := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hs := shape_pos hw
  refine le_stat _ p hn hx hw fun q hq hφ ↦ ?_
  have hq1 : 0 < q.1 := hq.1
  have h2 := half_h_le_prof_gap hw hq1
  have hφ' : q.1 * q.2 = p.1.1 * p.1.2 := hφ
  set u := q.1 / shape (logRatio x) with hu
  have hu0 : 0 < u := div_pos hq1 hs
  have e1 : q.1 = u * shape (logRatio x) := by rw [hu, div_mul_cancel₀ _ hs.ne']
  have h3 : 0 < 1 + a / n := by positivity
  have h4 := h_nonneg (mul_pos hu0 h3)
  have h5 := mul_le_mul_of_nonneg_left h1 hu0.le
  have h6 := mul_le_mul_of_nonneg_left h2 hn'.le
  have h7 := mul_nonneg hn'.le h4
  rw [h, Real.log_mul hu0.ne' h3.ne'] at h7
  have e2 : (n : ℝ) * (u * (1 + a / n) - 1 - (Real.log u + Real.log (1 + a / n))) =
      n * (u - 1 - Real.log u) + u * a - n * Real.log (1 + a / n) := by
    field_simp
    ring
  rw [e2] at h7
  rw [loss, hφ']
  change _ ≤ 2 * (n : ℝ) * (_ + q.1 * h (ratio p x))
  rw [h] at h6
  nth_rw 2 [e1]
  nlinarith

/-- No cutoff below `2 log 20` is uniformly valid for the mean. -/
theorem not_valid_mean {c : ℝ≥0∞} (hc : c < ENNReal.ofReal (2 * Real.log 20)) :
    ¬ Valid sampleLaw (stat fun q ↦ q.1 * q.2) 20⁻¹ c := by
  have hc' := (hc.trans ENNReal.ofReal_lt_top).ne
  have h1 : c.toReal < 2 * Real.log 20 := (ENNReal.lt_ofReal_iff_toReal_lt hc').mp hc
  have hc0 := ENNReal.toReal_nonneg (a := c)
  obtain ⟨a, hca, hac⟩ := exists_between h1
  obtain ⟨c', hac', hc2⟩ := exists_between hac
  have ha : 0 < a := hc0.trans_lt hca
  have hη : 0 < c' / a - 1 := by rw [sub_pos, one_lt_div ha]; exact hac'
  have hlev : (20⁻¹ : ℝ≥0∞) < ENNReal.ofReal (Real.exp (-c' / 2)) := by
    rw [← level_eq, ENNReal.ofReal_lt_ofReal_iff (Real.exp_pos _), Real.exp_lt_exp]
    linarith
  obtain ⟨b, hb, hb'⟩ := exists_between hlev
  have hlim : Tendsto (fun n : ℕ ↦ (n : ℝ) * Real.log (1 + a / n)) atTop (𝓝 a) :=
    (Real.tendsto_mul_log_one_add_div_atTop a).comp tendsto_natCast_atTop_atTop
  refine not_valid_of_eventually cornerTruth hb ?_
  filter_upwards [eventually_lt_corner tendsto_cornerTruth (ha.trans hac').le hη hb',
    hlim.eventually_const_lt hca, eventually_ge_atTop 2] with n h2 h3 hn
  refine h2.le.trans (measure_mono_ae ?_)
  filter_upwards [ae_sample (cornerTruth n) hn] with x hx hxs
  obtain ⟨h4, h5⟩ := hxs
  have hs := shape_pos hx.2
  have hα := (cornerTruth n).shape_pos
  refine lt_of_lt_of_le ?_ (le_stat_mean (cornerTruth n) (by omega) hx.1 hx.2 ha.le ?_)
  · rw [← ENNReal.ofReal_toReal hc']
    exact (ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc0).mpr h3
  · have h6 : (cornerTruth n).1.1 / shape (logRatio x) < c' / a := by
      linarith [(abs_lt.mp h5).2]
    rw [div_lt_div_iff₀ hs ha] at h6
    have h7 := mul_lt_mul_of_pos_right h4 hs
    have h8 : (cornerTruth n).1.1 * a <
        (cornerTruth n).1.1 * (2 * n * (shape (logRatio x) * h (ratio (cornerTruth n) x))) := by
      calc _ < c' * shape (logRatio x) := h6
        _ < _ := h7
        _ = _ := by ring
    exact (lt_of_mul_lt_mul_left h8 hα.le).le

/-- **The sharp uniform cutoff for the mean.** With shape and scale both unknown, the smallest
cutoff for the likelihood ratio statistic of the mean that is valid at level `0.05` uniformly over
all truths is `2 log 20`, the `0.95` quantile of `χ²₂`. -/
theorem cStar_mean : cStar sampleLaw (stat fun q ↦ q.1 * q.2) 20⁻¹ =
    ENNReal.ofReal (2 * Real.log 20) :=
  cStar_eq_of_valid (aemeasurable_stat _) valid_mean fun _ ↦ not_valid_mean

end GammaCorner

end Asymptotics.Uniform

end
