module

public import Asymptotics.Uniform.CLT
public import Asymptotics.Uniform.GammaMoments
import all Asymptotics.Families.Gamma
import TauCeti.Probability.Distributions.Gamma.Basic
import Mathlib.Analysis.SpecialFunctions.Pow.Integral
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.Tactic

set_option linter.style.header false

/-! # A uniform normal limit for gamma samples

Let `y i = x i / (α θ)` be the observations over the true mean, and
`ψ y = e √α (y - 1) + g (α h y - α k α) / √(m α)` with `e² + g² = 1`. Under a gamma law with shape
and rate `α` the function `ψ` has mean zero and variance one, because `h y` and `y` are
uncorrelated.

* `tendsto_rowSum`: a central limit theorem for rows of independent variables whose fourth
  moments are of smaller order than the row length.
* `tendsto_gammaSum`: the normalized sum of `ψ (y i)` tends to a standard normal law along every
  sequence of truths, if `e = 0` or `n α → ∞`. The weights may depend on `n`.
* `tendsto_measure_lt_abs`: for a normal limit, `P (s n < |T n|)` converges if `s n` does.

This is the limit theorem needed in Steps 4 and 5 of `dev/research/uniform-wilks/gamma.md`.

## Deviations

The chapter uses a normal limit for `W` and a joint normal limit with the sample mean. Here both are
one limit for a linear combination, so no joint law and no convergent weights are needed. The fourth
moments come from the exponential tail of `α h y`, and Lindeberg's condition replaces a rate.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology UnivariateML.Gamma TauCeti.Probability
open scoped ENNReal NNReal

namespace Asymptotics.Uniform

/-! ## Rows with small fourth moments -/

section Rows

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {P : ∀ n, Measure (Ω n)}
  [∀ n, IsProbabilityMeasure (P n)]

private theorem lindeberg_of_fourth {ν : ℕ → Measure ℝ} {f : ℕ → ℝ → ℝ} {K : ℕ → ℝ}
    (hf : ∀ n, Measurable (f n)) (h4 : ∀ n, Integrable (fun y ↦ f n y ^ 4) (ν n))
    (h2 : ∀ n, Integrable (fun y ↦ f n y ^ 2) (ν n))
    (hK : ∀ n, (∫ y, f n y ^ 4 ∂ν n) ≤ K n) (hlim : Tendsto (fun n : ℕ ↦ K n / n) atTop (𝓝 0)) :
    Lindeberg ν f := by
  intro δ hδ
  have h1 : Tendsto (fun n : ℕ ↦ K n / n / δ ^ 2) atTop (𝓝 0) := by
    simpa using hlim.div_const (δ ^ 2)
  refine squeeze_zero' (Eventually.of_forall fun n ↦ integral_nonneg fun y ↦ sq_nonneg _) ?_ h1
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hs : MeasurableSet {y | δ * √(n : ℝ) < |f n y|} :=
    measurableSet_lt measurable_const (continuous_abs.measurable.comp (hf n))
  calc ∫ y in {y | δ * √(n : ℝ) < |f n y|}, f n y ^ 2 ∂ν n
      ≤ ∫ y in {y | δ * √(n : ℝ) < |f n y|}, f n y ^ 4 / (δ ^ 2 * n) ∂ν n := by
        refine setIntegral_mono_on (h2 n).integrableOn ((h4 n).div_const _).integrableOn hs
          fun y hy ↦ ?_
        have hy' : δ * √(n : ℝ) < |f n y| := hy
        rw [le_div_iff₀ (by positivity)]
        have h3 : δ ^ 2 * n ≤ f n y ^ 2 := by
          rw [← sq_abs (f n y)]
          calc δ ^ 2 * n = (δ * √(n : ℝ)) ^ 2 := by rw [mul_pow, Real.sq_sqrt hn'.le]
            _ ≤ _ := by gcongr
        nlinarith [sq_nonneg (f n y)]
    _ ≤ ∫ y, f n y ^ 4 / (δ ^ 2 * n) ∂ν n :=
        setIntegral_le_integral ((h4 n).div_const _) (ae_of_all _ fun y ↦ by positivity)
    _ = (∫ y, f n y ^ 4 ∂ν n) / (δ ^ 2 * n) := integral_div _ _
    _ ≤ K n / (δ ^ 2 * n) := by gcongr; exact hK n
    _ = K n / n / δ ^ 2 := by field_simp

/-- A central limit theorem for rows. The variables `y n i` are independent with law `ν n`, the
functions `f n` have mean zero and variance one under `ν n`, and the fourth moments are `o(n)`. -/
theorem tendsto_rowSum {ν : ℕ → Measure ℝ} [∀ n, IsProbabilityMeasure (ν n)]
    {y : ∀ n, Fin n → Ω n → ℝ} (hy : ∀ n i, Measurable (y n i))
    (hind : ∀ n, iIndepFun (y n) (P n)) (hlaw : ∀ n i, (P n).map (y n i) = ν n)
    {f : ℕ → ℝ → ℝ} {K : ℕ → ℝ} (hf : ∀ n, Measurable (f n))
    (h2 : ∀ n, MemLp (f n) 2 (ν n)) (h0 : ∀ n, (∫ t, f n t ∂ν n) = 0)
    (h1 : ∀ n, (∫ t, f n t ^ 2 ∂ν n) = 1) (h4 : ∀ n, Integrable (fun t ↦ f n t ^ 4) (ν n))
    (hK : ∀ n, (∫ t, f n t ^ 4 ∂ν n) ≤ K n) (hlim : Tendsto (fun n : ℕ ↦ K n / n) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ scale n * ∑ i, f n (y n i ω)) atTop id P
      (gaussianReal 0 1) := by
  have hm (n : ℕ) : Measurable fun ω ↦ ∑ i, f n (y n i ω) :=
    Finset.measurable_fun_sum _ fun i _ ↦ (hf n).comp (hy n i)
  refine TendstoInDistribution.of_tendsto_charFun
    (fun n ↦ ((hm n).const_mul _).aemeasurable) aemeasurable_id fun t ↦ ?_
  have hL : Lindeberg ν fun n s ↦ t * f n s := by
    refine lindeberg_of_fourth (K := fun n ↦ t ^ 4 * K n) (fun n ↦ (hf n).const_mul t)
      (fun n ↦ ?_) (fun n ↦ ((h2 n).const_mul t).integrable_sq) (fun n ↦ ?_) ?_
    · simpa only [mul_pow] using (h4 n).const_mul (t ^ 4)
    · simp only [mul_pow]
      rw [integral_const_mul]
      have := hK n
      gcongr
    · have := hlim.const_mul (t ^ 4)
      rw [mul_zero] at this
      exact this.congr fun n ↦ by ring
  have h := tendsto_charFun_row_pow ν (Y := fun n s ↦ t * f n s) (v := t ^ 2)
    (fun n ↦ (h2 n).const_mul t) (fun n ↦ by rw [integral_const_mul, h0, mul_zero])
    (by simp only [mul_pow, integral_const_mul, h1, mul_one]; exact tendsto_const_nhds) hL
  rw [Measure.map_id, charFun_gaussianReal]
  convert h using 2 with n
  · have hind' : iIndepFun (fun i ω ↦ f n (y n i ω)) (P n) :=
      (hind n).comp (fun _ ↦ f n) fun _ ↦ hf n
    have he (i : Fin n) : (P n).map (fun ω ↦ f n (y n i ω)) = (ν n).map (f n) := by
      rw [← hlaw n i, Measure.map_map (hf n) (hy n i)]
      rfl
    have hm' (i : Fin n) : AEMeasurable (fun ω ↦ f n (y n i ω)) (P n) :=
      ((hf n).comp (hy n i)).aemeasurable
    rw [charFun_map_mul_comp (hm n).aemeasurable, hind'.charFun_map_fun_sum_eq_prod hm']
    simp only [he, Finset.prod_apply, Finset.prod_const, Finset.card_univ, Fintype.card_fin]
    rw [charFun_map_mul_comp (hf n).aemeasurable, mul_comm]
  · push_cast
    congr 1
    simp
    ring

/-- Tails of the absolute value with converging thresholds, for a standard normal limit. -/
theorem tendsto_measure_lt_abs {T : ∀ n, Ω n → ℝ}
    (hT : TendstoInDistribution T atTop id P (gaussianReal 0 1)) {s : ℕ → ℝ} {s₀ : ℝ}
    (hs : Tendsto s atTop (𝓝 s₀)) :
    Tendsto (fun n ↦ P n {ω | s n < |T n ω|}) atTop
      (𝓝 (gaussianReal 0 1 {t | s₀ < |t|})) := by
  have ha : TendstoInDistribution (fun n ω ↦ |T n ω|) atTop (fun t ↦ |t|) P
      (gaussianReal 0 1) := hT.continuous_comp (g := fun t : ℝ ↦ |t|) continuous_abs
  have hb : TendstoInDistribution (fun n ω ↦ |T n ω| + (s₀ - s n)) atTop (fun t ↦ |t|) P
      (gaussianReal 0 1) := by
    refine .of_tendsto_charFun (fun n ↦ (ha.forall_aemeasurable n).add_const _)
      ha.aemeasurable_limit fun t ↦ ?_
    have h1 := ha.tendsto_charFun t
    have h2 : Tendsto (fun n ↦ Complex.exp (((s₀ - s n) * t : ℝ) * Complex.I)) atTop (𝓝 1) := by
      have hc : Continuous fun u : ℝ ↦ Complex.exp (((s₀ - u) * t : ℝ) * Complex.I) := by
        fun_prop
      simpa [Function.comp_def] using (hc.tendsto s₀).comp hs
    have h3 := h1.mul h2
    rw [mul_one] at h3
    refine h3.congr fun n ↦ ?_
    have h4 : (P n).map (fun ω ↦ |T n ω| + (s₀ - s n)) =
        ((P n).map fun ω ↦ |T n ω|).map (· + (s₀ - s n)) :=
      (AEMeasurable.map_map_of_aemeasurable (g := fun u ↦ u + (s₀ - s n)) (by fun_prop)
        (ha.forall_aemeasurable n)).symm
    rw [h4, charFun_map_add_const]
    congr 2
    simp [mul_comm]
  have hnull : (gaussianReal 0 1).map (fun t : ℝ ↦ |t|) (frontier (Ioi s₀)) = 0 := by
    have := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
    rw [frontier_Ioi, Measure.map_apply (by fun_prop) (measurableSet_singleton _)]
    have hsub : (fun t : ℝ ↦ |t|) ⁻¹' {s₀} ⊆ {-s₀, s₀} := by
      intro t (ht : |t| = s₀)
      rcases abs_choice t with h | h <;> rw [h] at ht
      · exact .inr ht
      · exact .inl (by linarith)
    exact (((finite_singleton s₀).insert (-s₀)).subset hsub).measure_zero _
  have h := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hb.tendsto
    (E := Ioi s₀) (by simpa using hnull)
  simp only [ProbabilityMeasure.coe_mk] at h
  rw [Measure.map_apply (by fun_prop) measurableSet_Ioi] at h
  refine h.congr fun n ↦ ?_
  rw [Measure.map_apply_of_aemeasurable (hb.forall_aemeasurable n) measurableSet_Ioi]
  congr 1
  ext ω
  change s₀ < |T n ω| + (s₀ - s n) ↔ s n < |T n ω|
  constructor <;> intro h <;> linarith

end Rows

namespace GammaCorner

/-! ## Moments of one observation -/

private theorem moments_directional {a : ℝ} (ha : 0 < a) (u v : ℝ) :
    MemLp (fun y ↦ u * Real.log y - v * y) 2 (gammaMeasure a a) ∧
      (∫ y, (u * Real.log y - v * y) ∂gammaMeasure a a) = -u * scoreGap a - v ∧
      Var[fun y ↦ u * Real.log y - v * y; gammaMeasure a a] =
        deriv digamma a * u ^ 2 - 2 * u * v / a + v ^ 2 / a := by
  have hp : (a, a) ∈ domain := ⟨ha, ha⟩
  have := isProbabilityMeasure_gammaMeasure ha ha
  have he : Asymptotics.Gamma.directionStatistic (u, v) = fun y ↦ u * Real.log y - v * y := by
    funext y
    simp [Asymptotics.Gamma.directionStatistic]
  have hl : Asymptotics.Gamma.directionStatistic (1, 0) = Real.log := by
    funext y
    simp [Asymptotics.Gamma.directionStatistic]
  have h1 := (Asymptotics.Gamma.directional_partition_moments hp (u, v)).1
  have h3 := Asymptotics.Gamma.directional_variance_eq hp (u, v)
  obtain ⟨g1, g2, _⟩ := Asymptotics.Gamma.directional_partition_moments hp (1, 0)
  rw [he] at h1 h3
  rw [hl] at g1 g2
  refine ⟨h1, ?_, h3.trans (by field_simp)⟩
  have h4 : HasDerivAt (fun t : ℝ ↦ Real.log (Real.Gamma (a + t)) - (a + t) * Real.log a)
      (digamma a - Real.log a) 0 := by
    have h5 := (hasDerivAt_id (0 : ℝ)).const_add a
    have h6 : HasDerivAt (Real.log ∘ Real.Gamma) (digamma a) (a + id (0 : ℝ)) := by
      simpa using hasDerivAt_logGamma ha
    exact ((h6.comp 0 h5).sub (h5.mul_const (Real.log a))).congr_deriv (by simp)
  have h7 : (fun t : ℝ ↦ Asymptotics.Gamma.logPartition ((a, a) + t • (1, 0))) =
      fun t : ℝ ↦ Real.log (Real.Gamma (a + t)) - (a + t) * Real.log a := by
    funext t
    simp [Asymptotics.Gamma.logPartition]
  rw [h7, h4.deriv] at g2
  have g3 : Integrable Real.log (gammaMeasure a a) := g1.integrable (by norm_num)
  have g4 : Integrable (fun y : ℝ ↦ y) (gammaMeasure a a) := by
    simpa using integrable_pow_gammaMeasure ha ha 1
  have g5 : (∫ y, y ∂gammaMeasure a a) = 1 := by
    rw [integral_id_gammaMeasure ha ha, div_self ha.ne']
  rw [integral_sub (g3.const_mul u) (g4.const_mul v), integral_const_mul, integral_const_mul,
    ← g2, g5, scoreGap]
  ring

/-- The fourth moment of `a h y` from its exponential tail. -/
private theorem fourth_moment_h {a : ℝ} (ha : 0 < a) :
    Integrable (fun y ↦ (a * h y) ^ 4) (gammaMeasure a a) ∧
      (∫ y, (a * h y) ^ 4 ∂gammaMeasure a a) ≤ 24 := by
  have hpos : 0 ≤ᵐ[gammaMeasure a a] fun y ↦ a * h y := by
    filter_upwards [ae_pos_gammaMeasure a a] with y hy using mul_nonneg ha.le (h_nonneg hy)
  have hm : Measurable fun y ↦ a * h y := by fun_prop
  have h1 := lintegral_rpow_eq_lintegral_meas_lt_mul (gammaMeasure a a) hpos hm.aemeasurable
    (p := 4) (by norm_num)
  have hG : Integrable (fun t : ℝ ↦ Real.exp (-t) * t ^ ((4 : ℝ) - 1))
      (volume.restrict (Ioi 0)) := Real.GammaIntegral_convergent (by norm_num)
  have h2 : (∫⁻ y, ENNReal.ofReal ((a * h y) ^ (4 : ℝ)) ∂gammaMeasure a a) ≤
      ENNReal.ofReal 24 := by
    rw [h1]
    have h3 : (∫⁻ t in Ioi (0 : ℝ), gammaMeasure a a {y | t < a * h y} *
        ENNReal.ofReal (t ^ ((4 : ℝ) - 1))) ≤ ENNReal.ofReal 6 := by
      have h4 : (∫ t in Ioi (0 : ℝ), Real.exp (-t) * t ^ ((4 : ℝ) - 1)) = 6 := by
        rw [← Real.Gamma_eq_integral (by norm_num), show (4 : ℝ) = (3 : ℕ) + 1 by norm_num,
          Real.Gamma_nat_eq_factorial]
        norm_num [Nat.factorial]
      rw [← h4, ofReal_integral_eq_lintegral_ofReal hG]
      · refine setLIntegral_mono' measurableSet_Ioi fun t (ht : 0 < t) ↦ ?_
        rw [ENNReal.ofReal_mul (Real.exp_pos _).le]
        gcongr
        have h5 := gamma_tail ha (2 * t)
        rw [show -(2 * t) / 2 = -t by ring] at h5
        refine le_trans (measure_mono fun y (hy : t < a * h y) ↦ ?_) h5
        change 2 * t < 2 * a * h y
        linarith
      · filter_upwards [ae_restrict_mem measurableSet_Ioi] with t (ht : 0 < t)
        change (0 : ℝ) ≤ _
        positivity
    calc _ ≤ ENNReal.ofReal 4 * ENNReal.ofReal 6 := by gcongr
      _ = ENNReal.ofReal 24 := by
        rw [← ENNReal.ofReal_mul (by norm_num)]
        norm_num
  have h5 (y : ℝ) : (a * h y) ^ (4 : ℝ) = (a * h y) ^ 4 := by exact_mod_cast Real.rpow_natCast _ 4
  simp only [h5] at h2
  have h6 : 0 ≤ᵐ[gammaMeasure a a] fun y ↦ (a * h y) ^ 4 :=
    ae_of_all _ fun y ↦ show (0 : ℝ) ≤ _ by positivity
  have hm4 : AEStronglyMeasurable (fun y ↦ (a * h y) ^ 4) (gammaMeasure a a) :=
    (hm.pow_const 4).aestronglyMeasurable
  refine ⟨⟨hm4, ?_⟩, ?_⟩
  · rw [hasFiniteIntegral_iff_ofReal h6]
    exact h2.trans_lt ENNReal.ofReal_lt_top
  · rw [integral_eq_lintegral_of_nonneg_ae h6 hm4]
    exact ENNReal.toReal_le_of_le_ofReal (by norm_num) h2

/-- The coefficients of `(y - 1) ^ 4`. -/
private def c5 : ℕ → ℝ
  | 0 => 1
  | 1 => -4
  | 2 => 6
  | 3 => -4
  | _ => 1

private theorem fourth_moment_id {a : ℝ} (ha : 0 < a) :
    Integrable (fun y : ℝ ↦ (y - 1) ^ 4) (gammaMeasure a a) ∧
      (∫ y, (y - 1) ^ 4 ∂gammaMeasure a a) = 3 / a ^ 2 + 6 / a ^ 3 := by
  have := isProbabilityMeasure_gammaMeasure ha ha
  have hi (k : ℕ) := integrable_pow_gammaMeasure ha ha k
  have e : (fun y : ℝ ↦ (y - 1) ^ 4) = fun y ↦ ∑ k ∈ Finset.range 5, c5 k * y ^ k := by
    funext y
    simp only [Finset.sum_range_succ, Finset.sum_range_zero, c5]
    ring
  have hs (k : ℕ) (_ : k ∈ Finset.range 5) : Integrable (fun y : ℝ ↦ c5 k * y ^ k)
      (gammaMeasure a a) := (hi k).const_mul _
  rw [e]
  refine ⟨integrable_finsetSum _ hs, ?_⟩
  have G := Real.Gamma_pos_of_pos ha
  have g1 : Real.Gamma (a + 1) = a * Real.Gamma a := Real.Gamma_add_one ha.ne'
  have g2 : Real.Gamma (a + 2) = (a + 1) * (a * Real.Gamma a) := by
    rw [show a + 2 = (a + 1) + 1 by ring, Real.Gamma_add_one (by positivity), g1]
  have g3 : Real.Gamma (a + 3) = (a + 2) * ((a + 1) * (a * Real.Gamma a)) := by
    rw [show a + 3 = (a + 2) + 1 by ring, Real.Gamma_add_one (by positivity), g2]
  have g4 : Real.Gamma (a + 4) = (a + 3) * ((a + 2) * ((a + 1) * (a * Real.Gamma a))) := by
    rw [show a + 4 = (a + 3) + 1 by ring, Real.Gamma_add_one (by positivity), g3]
  rw [integral_finsetSum _ hs]
  simp only [integral_const_mul, integral_pow_gammaMeasure ha ha, Finset.sum_range_succ,
    Finset.sum_range_zero, c5]
  push_cast
  rw [add_zero, g1, g2, g3, g4]
  field_simp
  ring

/-- The standardized function of one observation over its mean. -/
@[expose] noncomputable def unit (e g a y : ℝ) : ℝ :=
  e * √a * (y - 1) + g * (a * h y - a * scoreGap a) / √(curv a)

private theorem measurable_unit (e g a : ℝ) : Measurable (unit e g a) := by
  unfold unit
  fun_prop

private theorem unit_moments {e g a : ℝ} (ha : 0 < a) (heg : e ^ 2 + g ^ 2 = 1) :
    MemLp (unit e g a) 2 (gammaMeasure a a) ∧ (∫ y, unit e g a y ∂gammaMeasure a a) = 0 ∧
      (∫ y, unit e g a y ^ 2 ∂gammaMeasure a a) = 1 := by
  have := isProbabilityMeasure_gammaMeasure ha ha
  have hm := curv_pos ha
  set s := √(curv a) with hs
  have hs0 : 0 < s := Real.sqrt_pos.mpr hm
  have hs2 : s ^ 2 = curv a := Real.sq_sqrt hm.le
  have hq : √a ^ 2 = a := Real.sq_sqrt ha.le
  have hq0 : 0 < √a := Real.sqrt_pos.mpr ha
  set u := -(g * a / s) with hu
  set v := -(e * √a + g * a / s) with hv
  set b := -u * scoreGap a - v with hb
  have he : unit e g a = fun y ↦ (u * Real.log y - v * y) - b := by
    funext y
    rw [unit, h, ← hs, hb, hu, hv]
    field_simp
    ring
  obtain ⟨h1, h2, h3⟩ := moments_directional ha u v
  have hL : MemLp (unit e g a) 2 (gammaMeasure a a) := by
    rw [he]
    exact h1.sub (memLp_const b)
  have h0 : (∫ y, unit e g a y ∂gammaMeasure a a) = 0 := by
    rw [he, integral_sub (h1.integrable (by norm_num)) (integrable_const b), h2]
    simp [hb]
  refine ⟨hL, h0, ?_⟩
  have h4 := variance_of_integral_eq_zero hL.aestronglyMeasurable.aemeasurable h0
  have h5 : Var[unit e g a; gammaMeasure a a] = 1 := by
    rw [he, variance_sub_const h1.aestronglyMeasurable, h3]
    have h6 : deriv digamma a = (s ^ 2 + a) / a ^ 2 := by
      rw [hs2, curv]
      field_simp
      ring
    rw [h6, hu, hv]
    have h7 : (-(e * √a + g * a / s)) ^ 2 = e ^ 2 * a + 2 * e * √a * (g * a / s) +
        (g * a / s) ^ 2 := by
      rw [neg_sq, add_sq, mul_pow, hq]
      ring
    rw [h7]
    field_simp
    linear_combination (s ^ 2) * heg
  rw [← h5, h4]

private theorem unit_fourth {e g a : ℝ} (ha : 0 < a) (heg : e ^ 2 + g ^ 2 = 1) :
    Integrable (fun y ↦ unit e g a y ^ 4) (gammaMeasure a a) ∧
      (∫ y, unit e g a y ^ 4 ∂gammaMeasure a a) ≤ 6424 + 48 * (e ^ 2 / a) := by
  have := isProbabilityMeasure_gammaMeasure ha ha
  have hm := half_lt_curv ha
  have hm0 := curv_pos ha
  obtain ⟨i1, b1⟩ := fourth_moment_id ha
  obtain ⟨i2, b2⟩ := fourth_moment_h ha
  have he1 : e ^ 2 ≤ 1 := by nlinarith [sq_nonneg g]
  have hg1 : g ^ 2 ≤ 1 := by nlinarith [sq_nonneg e]
  have hk0 := mul_pos ha (scoreGap_pos ha)
  have hk1 : a * scoreGap a < 1 := by
    have := mul_lt_mul_of_pos_left (scoreGap_lt_inv ha) ha
    rwa [mul_inv_cancel₀ ha.ne'] at this
  have hpt (y : ℝ) : unit e g a y ^ 4 ≤
      8 * (e ^ 2 * a ^ 2) * (y - 1) ^ 4 + (256 * (a * h y) ^ 4 + 256) := by
    have hp (p q : ℝ) : (p + q) ^ 4 ≤ 8 * p ^ 4 + 8 * q ^ 4 := by
      nlinarith [sq_nonneg (p - q), sq_nonneg (p + q), sq_nonneg (p ^ 2 - q ^ 2),
        mul_nonneg (sq_nonneg (p - q)) (sq_nonneg (p + q)), sq_nonneg (p * q),
        mul_nonneg (sq_nonneg (p - q)) (sq_nonneg (p - q)),
        mul_nonneg (sq_nonneg (p - q)) (add_nonneg (sq_nonneg p) (sq_nonneg q))]
    have h1 := hp (e * √a * (y - 1)) (g * (a * h y - a * scoreGap a) / √(curv a))
    have h2 := hp (a * h y) (-(a * scoreGap a))
    have e1 : (e * √a * (y - 1)) ^ 4 = e ^ 2 * (e ^ 2 * a ^ 2) * (y - 1) ^ 4 := by
      have : √a ^ 4 = a ^ 2 := by
        rw [show √a ^ 4 = (√a ^ 2) ^ 2 by ring, Real.sq_sqrt ha.le]
      rw [mul_pow, mul_pow, this]
      ring
    have e2 : (g * (a * h y - a * scoreGap a) / √(curv a)) ^ 4 =
        (g ^ 2) ^ 2 * (a * h y + -(a * scoreGap a)) ^ 4 / curv a ^ 2 := by
      have : √(curv a) ^ 4 = curv a ^ 2 := by
        rw [show √(curv a) ^ 4 = (√(curv a) ^ 2) ^ 2 by ring, Real.sq_sqrt hm0.le]
      rw [div_pow, this, mul_pow]
      ring
    have h3 : (e * √a * (y - 1)) ^ 4 ≤ e ^ 2 * a ^ 2 * (y - 1) ^ 4 := by
      rw [e1]
      have : 0 ≤ e ^ 2 * a ^ 2 * (y - 1) ^ 4 := by positivity
      nlinarith
    have h4 : (g * (a * h y - a * scoreGap a) / √(curv a)) ^ 4 ≤
        4 * (a * h y + -(a * scoreGap a)) ^ 4 := by
      rw [e2, div_le_iff₀ (by positivity)]
      have h5 : 0 ≤ (a * h y + -(a * scoreGap a)) ^ 4 := by positivity
      have h6 : (g ^ 2) ^ 2 ≤ 1 := by nlinarith [sq_nonneg g]
      have h7 : 1 ≤ 4 * curv a ^ 2 := by nlinarith
      nlinarith
    have h8 : (-(a * scoreGap a)) ^ 4 ≤ 1 := by
      rw [show (-(a * scoreGap a)) ^ 4 = (a * scoreGap a) ^ 4 by ring]
      exact pow_le_one₀ hk0.le hk1.le
    rw [unit]
    linarith
  have i3 : Integrable (fun y ↦ 256 * (a * h y) ^ 4 + 256) (gammaMeasure a a) :=
    (i2.const_mul 256).add (integrable_const 256)
  have hi := (i1.const_mul (8 * (e ^ 2 * a ^ 2))).add i3
  refine ⟨hi.mono' ((measurable_unit e g a).pow_const 4).aestronglyMeasurable
    (ae_of_all _ fun y ↦ ?_), ?_⟩
  · rw [Real.norm_of_nonneg (by positivity)]
    exact hpt y
  refine (integral_mono_of_nonneg (ae_of_all _ fun y ↦ show (0 : ℝ) ≤ _ by positivity) hi
    (ae_of_all _ hpt)).trans ?_
  have h9 : (∫ y, (8 * (e ^ 2 * a ^ 2) * (y - 1) ^ 4 + (256 * (a * h y) ^ 4 + 256))
      ∂gammaMeasure a a) = 8 * (e ^ 2 * a ^ 2) * (3 / a ^ 2 + 6 / a ^ 3) +
        (256 * (∫ y, (a * h y) ^ 4 ∂gammaMeasure a a) + 256) := by
    rw [integral_add (i1.const_mul _) i3,
      integral_add (i2.const_mul 256) (integrable_const 256), integral_const_mul,
      integral_const_mul, b1]
    simp
  refine h9.trans_le ?_
  have e3 : 8 * (e ^ 2 * a ^ 2) * (3 / a ^ 2 + 6 / a ^ 3) = 24 * e ^ 2 + 48 * (e ^ 2 / a) := by
    field_simp
    ring
  rw [e3]
  linarith

/-! ## The limit -/

/-- The normalized sum over a sample. -/
@[expose] noncomputable def normalSum (e g : ℝ) {n : ℕ} (p : Truth) (x : Fin n → ℝ) : ℝ :=
  scale n * ∑ i, unit e g p.1.1 (x i / (p.1.1 * p.1.2))

/-- **The uniform normal limit.** It holds along every sequence of truths if `e = 0`, and along
every sequence with `n α → ∞` otherwise. Both cases are the condition `e² / (n α) → 0`. -/
theorem tendsto_normalSum {p : ℕ → Truth} {e g : ℕ → ℝ} (heg : ∀ n, e n ^ 2 + g n ^ 2 = 1)
    (hp : Tendsto (fun n : ℕ ↦ e n ^ 2 / (n * (p n).1.1)) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ↦ normalSum (n := n) (e n) (g n) (p n)) atTop id
      (fun n ↦ sampleLaw n (p n)) (gaussianReal 0 1) := by
  have hα (n : ℕ) := (p n).shape_pos
  have hθ (n : ℕ) := (p n).scale_pos
  have hP (n : ℕ) := isProbabilityMeasure_gammaMeasure (hα n) (hα n)
  have hP' (n : ℕ) := isProbabilityMeasure_gammaMeasure (hα n) (inv_pos.mpr (hθ n))
  refine tendsto_rowSum (ν := fun n ↦ gammaMeasure (p n).1.1 (p n).1.1)
    (y := fun n i (x : Fin n → ℝ) ↦ x i / ((p n).1.1 * (p n).1.2)) 
    (f := fun n ↦ unit (e n) (g n) (p n).1.1)
    (K := fun n ↦ 6424 + 48 * (e n ^ 2 / (p n).1.1))
    (fun n i ↦ (measurable_pi_apply i).div_const _) (fun n ↦ ?_) (fun n i ↦ ?_)
    (fun n ↦ measurable_unit _ _ _) (fun n ↦ (unit_moments (hα n) (heg n)).1)
    (fun n ↦ (unit_moments (hα n) (heg n)).2.1) (fun n ↦ (unit_moments (hα n) (heg n)).2.2)
    (fun n ↦ (unit_fourth (hα n) (heg n)).1) (fun n ↦ (unit_fourth (hα n) (heg n)).2) ?_
  · exact iIndepFun_pi (μ := fun _ : Fin n ↦ gammaMeasure (p n).1.1 (p n).1.2⁻¹)
      (X := fun _ t ↦ t / ((p n).1.1 * (p n).1.2)) fun _ ↦ (by fun_prop)
  · have h1 : (sampleLaw n (p n)).map (fun x ↦ x i) = gammaMeasure (p n).1.1 (p n).1.2⁻¹ :=
      (measurePreserving_eval (fun _ : Fin n ↦ gammaMeasure (p n).1.1 (p n).1.2⁻¹) i).map_eq
    have hc : 0 < ((p n).1.1 * (p n).1.2)⁻¹ := inv_pos.mpr (mul_pos (hα n) (hθ n))
    have h2 := gammaMeasure_map_const_mul (a := (p n).1.1) (r := (p n).1.2⁻¹) hc
    have h3 : (p n).1.2⁻¹ / ((p n).1.1 * (p n).1.2)⁻¹ = (p n).1.1 := by
      have := hθ n
      have := hα n
      field_simp
    have hi : Measurable fun x : Fin n → ℝ ↦ x i := measurable_pi_apply i
    rw [h3, ← h1, Measure.map_map (measurable_const_mul _) hi] at h2
    rw [← h2]
    congr 1
    funext x
    simp [div_eq_inv_mul]
  · have h1 := (tendsto_const_div_atTop_nhds_zero_nat (6424 : ℝ)).add (hp.const_mul 48)
    rw [mul_zero, add_zero] at h1
    refine h1.congr fun n ↦ ?_
    have := (hα n).ne'
    rcases eq_or_ne (n : ℝ) 0 with hn | hn
    · simp [hn]
    · field_simp

/-- The normalized sum in terms of the sample mean and `W`. -/
theorem normalSum_eq (e g : ℝ) {n : ℕ} (hn : 0 < n) (p : Truth) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    normalSum e g p x = e * (√(n * p.1.1) * (ratio p x - 1)) +
      g * (√n * (p.1.1 * (logRatio x - scoreGap p.1.1)) +
        √n * (p.1.1 * h (ratio p x))) / √(curv p.1.1) := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hμ := mul_pos p.shape_pos p.scale_pos
  have hr := ratio_pos p hn hx
  have hm := avg_pos hn hx
  have h3 : logRatio x = Real.log (avg x) - avgLog x := by simp [logRatio, avg, avgLog]
  have e1 : ∑ i, x i / (p.1.1 * p.1.2) = n * ratio p x := by
    rw [ratio, avg, ← Finset.sum_div]
    field_simp
  have e2 : ∑ i, Real.log (x i / (p.1.1 * p.1.2)) = n * (Real.log (ratio p x) - logRatio x) := by
    have : ∀ i, Real.log (x i / (p.1.1 * p.1.2)) = Real.log (x i) - Real.log (p.1.1 * p.1.2) :=
      fun i ↦ Real.log_div (hx i).ne' hμ.ne'
    have e3 : ∑ i, Real.log (x i) = n * avgLog x := by
      rw [avgLog, avg]
      field_simp
    simp only [this, Finset.sum_sub_distrib, e3, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul]
    rw [h3, ratio, Real.log_div hm.ne' hμ.ne']
    ring
  have hs : scale n * n = √n := by
    rw [scale, inv_mul_eq_div, Real.div_sqrt]
  have e4 : ∑ i, unit e g p.1.1 (x i / (p.1.1 * p.1.2)) =
      n * (e * √p.1.1 * (ratio p x - 1) + g * (p.1.1 * (logRatio x - scoreGap p.1.1) +
        p.1.1 * h (ratio p x)) / √(curv p.1.1)) := by
    simp only [unit, h]
    have e5 (y : ℝ) : e * √p.1.1 * (y - 1) + g * (p.1.1 * (y - 1 - Real.log y) -
        p.1.1 * scoreGap p.1.1) / √(curv p.1.1) =
        (e * √p.1.1 + g * p.1.1 / √(curv p.1.1)) * y - g * p.1.1 / √(curv p.1.1) * Real.log y -
          (e * √p.1.1 + g * p.1.1 / √(curv p.1.1) * (1 + scoreGap p.1.1)) := by ring
    simp only [e5, Finset.sum_sub_distrib, ← Finset.mul_sum, e1, e2, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    ring
  rw [normalSum, e4, ← mul_assoc, hs, Real.sqrt_mul hn'.le]
  ring

end GammaCorner

end Asymptotics.Uniform

end
