module

public import Asymptotics.Reparam.Concave
public import UnivariateML.Family.ClosedForm
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.MeasureTheory.Measure.Prod
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases
import Mathlib.Probability.Moments.MGFAnalytic
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Inverse Gaussian MLE with both mean and shape free

The natural coordinates are the positive pair (lambda / mu squared, lambda).
The concave likelihood limit is proved there and transferred to mean and shape.
-/

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.InvGauss

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "coord" => PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ)

@[expose] def positiveQuadrant : Set V := {p | 0 < p 0 ∧ 0 < p 1}

theorem isOpen_positiveQuadrant : IsOpen positiveQuadrant :=
  (isOpen_lt continuous_const (coord 0)).inter
    (isOpen_lt continuous_const (coord 1))

theorem convex_positiveQuadrant : Convex ℝ positiveQuadrant := by
  intro x hx y hy u v hu hv huv
  change 0 < u * x 0 + v * y 0 ∧ 0 < u * x 1 + v * y 1
  obtain ⟨hx₀, hx₁⟩ := hx
  obtain ⟨hy₀, hy₁⟩ := hy
  rcases hu.eq_or_lt with h | h
  · simp [← h, show v = 1 by linarith, hy₀, hy₁]
  · constructor <;> positivity

@[expose] noncomputable def toNatural (p : V) : V :=
  !₂[p 1 / p 0 ^ 2, p 1]

@[expose] noncomputable def toMeanShape (p : V) : V :=
  !₂[Real.sqrt (p 1 / p 0), p 1]

theorem toNatural_mapsTo : MapsTo toNatural positiveQuadrant positiveQuadrant := by
  rintro p ⟨h₀, h₁⟩
  change 0 < p 1 / p 0 ^ 2 ∧ 0 < p 1
  exact ⟨by positivity, h₁⟩

theorem toMeanShape_mapsTo : MapsTo toMeanShape positiveQuadrant positiveQuadrant := by
  rintro p ⟨h₀, h₁⟩
  change 0 < Real.sqrt (p 1 / p 0) ∧ 0 < p 1
  exact ⟨by positivity, h₁⟩

theorem toNatural_toMeanShape {p : V} (hp : p ∈ positiveQuadrant) :
    toNatural (toMeanShape p) = p := by
  obtain ⟨h₀, h₁⟩ := hp
  ext i
  fin_cases i
  · change p 1 / (Real.sqrt (p 1 / p 0)) ^ 2 = p 0
    rw [Real.sq_sqrt (by positivity)]
    field_simp
  · rfl

theorem toMeanShape_toNatural {p : V} (hp : p ∈ positiveQuadrant) :
    toMeanShape (toNatural p) = p := by
  obtain ⟨h₀, h₁⟩ := hp
  ext i
  fin_cases i
  · change Real.sqrt (p 1 / (p 1 / p 0 ^ 2)) = p 0
    rw [show p 1 / (p 1 / p 0 ^ 2) = p 0 ^ 2 by field_simp,
      Real.sqrt_sq h₀.le]
  · rfl

theorem measurable_toNatural : Measurable toNatural := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact (coord 1).measurable.div ((coord 0).measurable.pow_const 2)
  · exact (coord 1).measurable

theorem measurable_toMeanShape : Measurable toMeanShape := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact Real.continuous_sqrt.measurable.comp ((coord 1).measurable.div (coord 0).measurable)
  · exact (coord 1).measurable

/-- The existing full log likelihood on a singleton sample. -/
@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ :=
  UnivariateML.InverseGaussian.logLik (fun _ : Fin 1 ↦ x) (p 0) (p 1)

@[expose] noncomputable def logPartition (p : V) : ℝ :=
  Real.log (2 * Real.pi) / 2 - Real.log (p 1) / 2 - Real.sqrt (p 0 * p 1)

@[expose] noncomputable def naturalLogDensity (x : ℝ) (p : V) : ℝ :=
  -(3 / 2) * Real.log x - p 0 * x / 2 - p 1 * x⁻¹ / 2 - logPartition p

theorem logDensity_eq_natural {p : V} (hp : p ∈ positiveQuadrant) {x : ℝ} (hx : 0 < x) :
    logDensity x p = naturalLogDensity x (toNatural p) := by
  obtain ⟨h₀, h₁⟩ := hp
  rw [logDensity, UnivariateML.InverseGaussian.logLik_formula]
  simp only [Nat.cast_one, one_div, Fin.sum_univ_one, UnivariateML.InverseGaussian.residual]
  change _ = -(3 / 2) * Real.log x - p 1 / p 0 ^ 2 * x / 2 - p 1 * x⁻¹ / 2 -
    (Real.log (2 * Real.pi) / 2 - Real.log (p 1) / 2 -
      Real.sqrt (p 1 / p 0 ^ 2 * p 1))
  rw [show p 1 / p 0 ^ 2 * p 1 = (p 1 / p 0) ^ 2 by field_simp,
    Real.sqrt_sq (by positivity)]
  field_simp
  ring

/-- Concavity in the natural coordinates (lambda / mu squared, lambda). -/
theorem naturalLogDensity_concave (x : ℝ) : ConcaveOn ℝ positiveQuadrant (naturalLogDensity x) := by
  refine ⟨convex_positiveQuadrant, ?_⟩
  intro p hp q hq u v hu hv huv
  obtain ⟨hp₀, hp₁⟩ := hp
  obtain ⟨hq₀, hq₁⟩ := hq
  have hl := strictConcaveOn_log_Ioi.concaveOn.2 hp₁ hq₁ hu hv huv
  have hgeo : u * Real.sqrt (p 0 * p 1) + v * Real.sqrt (q 0 * q 1) ≤
      Real.sqrt ((u * p 0 + v * q 0) * (u * p 1 + v * q 1)) := by
    have hfac (a b : ℝ) (ha : 0 ≤ a) (hb : 0 ≤ b) :
        Real.sqrt (a * b) = Real.sqrt a * Real.sqrt b := Real.sqrt_mul ha _
    rw [hfac _ _ hp₀.le hp₁.le, hfac _ _ hq₀.le hq₁.le]
    apply Real.le_sqrt_of_sq_le
    have h₀ := Real.sq_sqrt hp₀.le
    have h₁ := Real.sq_sqrt hp₁.le
    have h₂ := Real.sq_sqrt hq₀.le
    have h₃ := Real.sq_sqrt hq₁.le
    have h := mul_nonneg (mul_nonneg hu hv)
      (sq_nonneg (Real.sqrt (p 0) * Real.sqrt (q 1) - Real.sqrt (q 0) * Real.sqrt (p 1)))
    linear_combination h + u^2 * (Real.sqrt (p 1))^2 * h₀ + u^2 * p 0 * h₁ +
      v^2 * (Real.sqrt (q 1))^2 * h₂ + v^2 * q 0 * h₃ +
      u*v*(Real.sqrt (q 1))^2*h₀ + u*v*p 0*h₃ +
      u*v*(Real.sqrt (p 1))^2*h₂ + u*v*q 0*h₁
  change u * Real.log (p 1) + v * Real.log (q 1) ≤
    Real.log (u * p 1 + v * q 1) at hl
  unfold naturalLogDensity logPartition
  simp only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
  linear_combination hgeo + hl / 2 +
    (-(3 / 2) * Real.log x - Real.log (2 * Real.pi) / 2) * huv


private theorem integral_shifted_square {u v : ℝ} (hu : 0 < u) (hv : 0 < v) :
    let f := fun t : ℝ ↦ Real.exp (-(u * t - v / t) ^ 2)
    IntegrableOn f (Ioi 0) ∧ (∫ t in Ioi 0, f t) = Real.sqrt Real.pi / (2 * u) := by
  dsimp only
  let g (t : ℝ) := u * t - v / t
  let f (t : ℝ) := Real.exp (-(g t) ^ 2)
  let k (t : ℝ) := u + v / t ^ 2
  have hd (t : ℝ) (ht : t ∈ Ioi 0) : HasDerivWithinAt g (k t) (Ioi 0) t := by
    have ht' : t ≠ 0 := (mem_Ioi.mp ht).ne'
    apply HasDerivAt.hasDerivWithinAt
    convert ((hasDerivAt_id t).const_mul u).sub
      ((hasDerivAt_const t v).fun_div (hasDerivAt_id t) ht') using 1
    · rfl
    · simp [k, id, neg_div]
  have hmono : StrictMonoOn g (Ioi 0) :=
    strictMonoOn_of_deriv_pos (convex_Ioi _) (fun t ht ↦ (hd t ht).continuousWithinAt)
      (fun t ht ↦ by
        rw [interior_Ioi] at ht
        rw [← derivWithin_of_isOpen isOpen_Ioi ht, (hd t ht).derivWithin (uniqueDiffOn_Ioi _ _ ht)]
        dsimp [k]
        positivity)
  have hsurj : g '' Ioi 0 = univ := by
    apply eq_univ_of_forall
    intro y
    let s := Real.sqrt (y ^ 2 + 4 * u * v)
    have hsq : s ^ 2 = y ^ 2 + 4 * u * v := Real.sq_sqrt (by positivity)
    have hs : 0 ≤ s := Real.sqrt_nonneg _
    have hgt : -y < s := by
      have hp : 0 < 4 * u * v := by positivity
      by_contra! h
      have := mul_nonneg (show 0 ≤ -y - s by linarith) (show 0 ≤ -y + s by linarith)
      nlinarith
    let t := (y + s) / (2 * u)
    have ht : 0 < t := div_pos (by linarith) (by positivity)
    refine ⟨t, ht, ?_⟩
    dsimp [g]
    field_simp [ht.ne']
    dsimp [t]
    field_simp
    nlinarith only [hsq]
  have hpos (t : ℝ) : 0 < k t := by dsimp [k]; positivity
  have hi : IntegrableOn (fun t ↦ k t * f t) (Ioi 0) := by
    have h := (integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioi hd
      hmono.injOn (fun y : ℝ ↦ Real.exp (-y ^ 2))).mp (by
        rw [hsurj, integrableOn_univ]
        simpa using integrable_exp_neg_mul_sq (show 0 < (1 : ℝ) by norm_num))
    simpa [abs_of_pos (hpos _), f, smul_eq_mul] using h
  have he : (∫ t in Ioi 0, k t * f t) = Real.sqrt Real.pi := by
    have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioi hd hmono.injOn
      (fun y : ℝ ↦ Real.exp (-y ^ 2))
    rw [hsurj, setIntegral_univ] at h
    have hg : (∫ x : ℝ, Real.exp (-x ^ 2)) = Real.sqrt Real.pi := by
      simpa using integral_gaussian (1 : ℝ)
    rw [hg] at h
    simpa [abs_of_pos (hpos _), f, smul_eq_mul] using h.symm
  have hf : IntegrableOn f (Ioi 0) := by
    refine (hi.const_mul u⁻¹).mono' (by dsimp [f, g]; fun_prop) ?_
    exact ae_of_all _ fun t ↦ by
      rw [Real.norm_of_nonneg (Real.exp_pos _).le]
      dsimp [k]
      have h : 0 ≤ u⁻¹ * (v / t ^ 2) := by positivity
      rw [← mul_assoc, mul_add, inv_mul_cancel₀ hu.ne']
      nlinarith only [mul_nonneg h (Real.exp_pos (-(g t) ^ 2)).le]
  have hequiv : (∫ t in Ioi 0, (v / t ^ 2) * f t) = u * (∫ t in Ioi 0, f t) := by
    let c := v / u
    have hc : 0 < c := by dsimp [c]; positivity
    let inv (t : ℝ) := c / t
    have hid (t : ℝ) (ht : t ∈ Ioi 0) : HasDerivWithinAt inv (-(c / t ^ 2)) (Ioi 0) t := by
      apply HasDerivAt.hasDerivWithinAt
      simpa [inv, neg_div] using
        (hasDerivAt_const t c).fun_div (hasDerivAt_id t) (mem_Ioi.mp ht).ne'
    have hinj : InjOn inv (Ioi 0) := fun t _ s _ h ↦
      inv_injective (mul_left_cancel₀ hc.ne' (by simpa [inv, div_eq_mul_inv] using h))
    have himage : inv '' Ioi 0 = Ioi 0 := by
      ext t
      constructor
      · rintro ⟨s, hs, rfl⟩
        exact div_pos hc hs
      · intro ht
        refine ⟨c / t, div_pos hc ht, ?_⟩
        dsimp [inv]
        field_simp [hc.ne', (mem_Ioi.mp ht).ne']
    have hs := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioi hid hinj f
    rw [himage] at hs
    rw [hs, ← integral_const_mul]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro t ht
    have ht₀ := (mem_Ioi.mp ht).ne'
    have hfg : g (inv t) = -g t := by
      dsimp [g, inv, c]
      field_simp
      ring
    change v / t ^ 2 * f t = u * (|-(c / t ^ 2)| * f (inv t))
    rw [show f (inv t) = f t by simp [f, hfg],
      abs_neg, abs_of_nonneg (div_nonneg hc.le (sq_nonneg _))]
    dsimp [c]
    field_simp
  refine ⟨hf, ?_⟩
  have hj : IntegrableOn (fun t ↦ v / t ^ 2 * f t) (Ioi 0) := by
    convert hi.sub (hf.const_mul u) using 1
    ext t
    simp [k]
    ring
  simp_rw [k, add_mul] at he
  rw [integral_add (hf.const_mul u) hj, integral_const_mul, hequiv] at he
  apply (eq_div_iff (show 2 * u ≠ 0 by positivity)).2
  linarith

/-- Inverse Gaussian observation law, indexed by its positive natural coefficients. -/
noncomputable def naturalMeasure (p : V) : Measure ℝ :=
  (volume.restrict (Ioi 0)).withDensity (fun x ↦ ENNReal.ofReal (Real.exp (naturalLogDensity x p)))

private theorem integrable_normalized {p : V} (hp : p ∈ positiveQuadrant) :
    IntegrableOn (fun x ↦ Real.exp (naturalLogDensity x p)) (Ioi 0) ∧
      (∫ x in Ioi 0, Real.exp (naturalLogDensity x p)) = 1 := by
  obtain ⟨ha, hb⟩ := hp
  let u := Real.sqrt (p 1 / 2)
  let v := Real.sqrt (p 0 / 2)
  have hu : 0 < u := by dsimp [u]; positivity
  have hv : 0 < v := by dsimp [v]; positivity
  have hu2 : u ^ 2 = p 1 / 2 := Real.sq_sqrt (by positivity)
  have hv2 : v ^ 2 = p 0 / 2 := Real.sq_sqrt (by positivity)
  let j (t : ℝ) := (t⁻¹) ^ 2
  let k (t : ℝ) := -(2 / t ^ 3)
  have hd (t : ℝ) (ht : t ∈ Ioi 0) : HasDerivWithinAt j (k t) (Ioi 0) t := by
    have ht' := (mem_Ioi.mp ht).ne'
    apply HasDerivAt.hasDerivWithinAt
    convert ((hasDerivAt_id t).inv ht').pow 2 using 1
    · rfl
    · dsimp [k, id]
      field_simp
  have hj : InjOn j (Ioi 0) := by
    intro t ht s hs he
    have ht' : 0 < t⁻¹ := inv_pos.mpr ht
    have hs' : 0 < s⁻¹ := inv_pos.mpr hs
    apply inv_injective
    have hf : (t⁻¹ - s⁻¹) * (t⁻¹ + s⁻¹) = 0 := by dsimp [j] at he; nlinarith
    exact sub_eq_zero.mp ((mul_eq_zero.mp hf).resolve_right (by positivity))
  have himage : j '' Ioi 0 = Ioi 0 := by
    ext t
    constructor
    · rintro ⟨s, hs, rfl⟩
      exact pow_pos (inv_pos.mpr hs) _
    · intro ht
      exact ⟨(Real.sqrt t)⁻¹, inv_pos.mpr (Real.sqrt_pos.mpr ht), by
        simp [j, Real.sq_sqrt (mem_Ioi.mp ht).le]⟩
  let f (t : ℝ) := Real.exp (-(u * t - v / t) ^ 2)
  have hπ := Real.pi_pos
  have hπ' : 0 < Real.sqrt Real.pi := by positivity
  have hsqrt : Real.sqrt (p 0 * p 1) = 2 * u * v := by
    rw [show p 0 * p 1 = (2 * u * v)^2 by
      rw [mul_pow, mul_pow, hu2, hv2]; ring, Real.sqrt_sq (by positivity)]
  have hconst : Real.exp (Real.log (p 1) / 2 - Real.log (2 * Real.pi) / 2) =
      u / Real.sqrt Real.pi := by
    rw [Real.exp_sub]
    have hs (a : ℝ) (ha : 0 < a) : Real.exp (Real.log a / 2) = Real.sqrt a := by
      apply (sq_eq_sq₀ (Real.exp_pos _).le (Real.sqrt_nonneg _)).mp
      rw [← Real.exp_nat_mul, Real.sq_sqrt ha.le]
      rw [show ((2 : ℕ) : ℝ) * (Real.log a / 2) = Real.log a by ring, Real.exp_log ha]
    rw [hs _ hb, hs _ (by positivity), Real.sqrt_mul (by norm_num : 0 ≤ (2 : ℝ)),
      show u = Real.sqrt (p 1) / Real.sqrt 2 from Real.sqrt_div hb.le _]
    field_simp
  have he : EqOn (fun t ↦ |k t| • Real.exp (naturalLogDensity (j t) p))
      (fun t ↦ (2 * u / Real.sqrt Real.pi) * f t) (Ioi 0) := by
    intro t ht
    have ht' : 0 < t := ht
    have hlog : Real.log (j t) = -2 * Real.log t := by
      simp [j, Real.log_pow]
    have hrewrite : naturalLogDensity (j t) p =
        3 * Real.log t + (Real.log (p 1) / 2 - Real.log (2 * Real.pi) / 2) -
          (u * t - v / t)^2 := by
      rw [naturalLogDensity, logPartition, hlog, hsqrt]
      dsimp [j]
      rw [← inv_pow, inv_inv]
      field_simp
      linear_combination (2 * t^4) * hu2 + 2 * hv2
    have htprod : Real.exp (3 * Real.log t) = t^3 := by
      change Real.exp ((3 : ℕ) * Real.log t) = t ^ 3
      rw [Real.exp_nat_mul, Real.exp_log ht']
    change |-(2 / t^3)| * Real.exp (naturalLogDensity (j t) p) = _
    rw [hrewrite, Real.exp_sub, Real.exp_add, hconst, htprod, abs_neg,
      abs_of_nonneg (by positivity : 0 ≤ 2 / t^3), div_eq_mul_inv _ (Real.exp _), ← Real.exp_neg]
    dsimp [f]
    field_simp
  have hf := integral_shifted_square hu hv
  refine ⟨?_, ?_⟩
  · have h := integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioi hd hj
      (fun x ↦ Real.exp (naturalLogDensity x p))
    rw [himage, integrableOn_congr_fun he measurableSet_Ioi] at h
    exact h.mpr (hf.1.const_mul _)
  · have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioi hd hj
      (fun x ↦ Real.exp (naturalLogDensity x p))
    rw [himage] at h
    rw [h, setIntegral_congr_fun measurableSet_Ioi he, integral_const_mul, hf.2]
    field_simp

theorem isProbabilityMeasure_naturalMeasure {p : V} (hp : p ∈ positiveQuadrant) :
    IsProbabilityMeasure (naturalMeasure p) := by
  constructor
  rw [naturalMeasure, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (integrable_normalized hp).1
      (ae_of_all _ fun _ ↦ (Real.exp_pos _).le), (integrable_normalized hp).2, ENNReal.ofReal_one]


/-- The same observation law indexed by the mean and shape. -/
noncomputable def measure (p : V) : Measure ℝ := naturalMeasure (toNatural p)

theorem measure_eq_withDensity {p : V} (hp : p ∈ positiveQuadrant) :
    measure p = (volume.restrict (Ioi 0)).withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p))) := by
  unfold measure naturalMeasure
  apply withDensity_congr_ae
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with x hx
  rw [logDensity_eq_natural hp hx]

theorem isProbabilityMeasure_measure {p : V} (hp : p ∈ positiveQuadrant) :
    IsProbabilityMeasure (measure p) :=
  isProbabilityMeasure_naturalMeasure (toNatural_mapsTo hp)

private theorem naturalMeasure_ae_pos (p : V) : ∀ᵐ x ∂naturalMeasure p, 0 < x := by
  exact (withDensity_absolutelyContinuous _ _) (ae_iff.mp (ae_restrict_mem measurableSet_Ioi))

private theorem naturalMeasure_singleton (p : V) (x : ℝ) : naturalMeasure p {x} = 0 :=
  (withDensity_absolutelyContinuous _ _)
    (measure_mono_null (show ({x} : Set ℝ) ∩ Ioi 0 ⊆ {x} from inter_subset_left)
      (measure_singleton x) |> (Measure.restrict_apply (measurableSet_singleton x)).trans)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem sample_ae_nonconstant [IsProbabilityMeasure P] {p : V}
    (hp : p ∈ positiveQuadrant) (sample : IIDSample P (naturalMeasure p)) :
    ∀ᵐ ω ∂P, sample.obs 0 ω ≠ sample.obs 1 ω := by
  let _ := isProbabilityMeasure_naturalMeasure hp
  have hoff : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
    (measurableSet_eq_fun measurable_fst measurable_snd).compl
  have hprod := (sample.independent.indepFun (show (0 : ℕ) ≠ 1 by decide)).map_prod_eq_prod_map_map
    (sample.law 0).aemeasurable (sample.law 1).aemeasurable
  rw [(sample.law 0).map_eq, (sample.law 1).map_eq] at hprod
  rw [← ae_map_iff ((sample.law 0).aemeasurable.prodMk (sample.law 1).aemeasurable)
    hoff, hprod]
  refine (Measure.ae_prod_iff_ae_ae hoff).2 ?_
  exact ae_of_all _ fun x ↦ by
    rw [ae_iff]
    simpa [eq_comm] using naturalMeasure_singleton p x

@[expose] def parameter (p : V) (hp : p ∈ positiveQuadrant) : InteriorPoint V :=
  ⟨positiveQuadrant, isOpen_positiveQuadrant, p, hp⟩

private theorem sampleLogLikelihood_eq {ν : Measure ℝ} (sample : IIDSample P ν)
    (n : ℕ) (ω : Ω) (p : V) : sampleLogLikelihood sample logDensity n ω p =
      UnivariateML.InverseGaussian.logLik (fun i : Fin n ↦ sample.obs i ω) (p 0) (p 1) := by
  rw [UnivariateML.InverseGaussian.logLik_formula]
  rw [sampleLogLikelihood_eq_fin]
  simp only [finLogLikelihood, logDensity, UnivariateML.InverseGaussian.logLik_formula,
    Nat.cast_one, Fin.sum_univ_one, UnivariateML.InverseGaussian.residual]
  simp only [Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul]
  ring

/-- For positive observations the reciprocal-shape gap is positive exactly
when the sample contains two distinct observations. -/
theorem inverse_shape_gap_pos_iff {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    0 < (∑ i, (x i)⁻¹) / n - (UnivariateML.InverseGaussian.mean x)⁻¹ ↔
      ∃ i j, x i ≠ x j := by
  rw [← UnivariateML.InverseGaussian.inverse_shape_at_mean hn hx]
  constructor
  · intro h
    by_contra! he
    let i : Fin n := ⟨0, hn⟩
    have hi (j : Fin n) : x j = x i := he j i
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    have hm : UnivariateML.InverseGaussian.mean x = x i := by
      unfold UnivariateML.InverseGaussian.mean
      have hsum : (∑ j, x j) = (n : ℝ) * x i := by
        rw [Finset.sum_congr rfl (fun j _ ↦ hi j)]
        simp [nsmul_eq_mul]
      rw [hsum]
      field_simp
    have hr :
        UnivariateML.InverseGaussian.residual x (UnivariateML.InverseGaussian.mean x) = 0 := by
      simp [UnivariateML.InverseGaussian.residual, hm, hi]
    simp [UnivariateML.InverseGaussian.shape, hr] at h
  · intro h
    obtain ⟨hmem, _⟩ := (UnivariateML.InverseGaussian.jointMLE hn hx h
      (UnivariateML.InverseGaussian.mean x,
        UnivariateML.InverseGaussian.shape x (UnivariateML.InverseGaussian.mean x))).mpr rfl
    exact inv_pos.mpr hmem.2

/-- The measurable closed-form estimator attains the maximum almost surely
at each sample size at least two. -/
theorem exists_measurable_mle [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (measure p)) :
    ∃ m : EstimatorSequence Ω V, (∀ n ω, m.estimate n ω ∈ positiveQuadrant) ∧
      ∀ n ≥ 2, ∀ᵐ ω ∂P,
      (let x := fun i : Fin n ↦ sample.obs i ω;
        m.estimate n ω 0 = UnivariateML.InverseGaussian.mean x ∧
        (m.estimate n ω 1)⁻¹ = (∑ i, (x i)⁻¹) / n -
          (UnivariateML.InverseGaussian.mean x)⁻¹) ∧
      m.estimate n ω ∈ positiveQuadrant ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) positiveQuadrant (m.estimate n ω) := by
  classical
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  let x (n : ℕ) (ω : Ω) (i : Fin n) := obs i ω
  let μ (n : ℕ) (ω : Ω) := UnivariateML.InverseGaussian.mean (x n ω)
  let shapeHat (n : ℕ) (ω : Ω) := UnivariateML.InverseGaussian.shape (x n ω) (μ n ω)
  have hobs (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  have hμ (n : ℕ) : Measurable (μ n) := by
    unfold μ UnivariateML.InverseGaussian.mean x
    fun_prop
  have hshape (n : ℕ) : Measurable (shapeHat n) := by
    unfold shapeHat UnivariateML.InverseGaussian.shape UnivariateML.InverseGaussian.residual x
    fun_prop
  let raw : ℕ → Ω → V := fun n ω ↦ !₂[μ n ω, shapeHat n ω]
  have hraw (n : ℕ) : Measurable (raw n) := by
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact hμ n
    · exact hshape n
  let m : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ if raw n ω ∈ positiveQuadrant then raw n ω else !₂[1, 1], fun n ↦
      (hraw n).piecewise (isOpen_positiveQuadrant.measurableSet.preimage (hraw n))
        measurable_const⟩
  refine ⟨m, ?_, fun n hn ↦ ?_⟩
  · intro n ω
    by_cases h : raw n ω ∈ positiveQuadrant
    · simp [m, h]
    · simpa [m, h] using (show (!₂[1, 1] : V) ∈ positiveQuadrant from
        ⟨zero_lt_one, zero_lt_one⟩)
  have hpos : ∀ᵐ ω ∂P, ∀ i : ℕ, 0 < sample.obs i ω := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
      (naturalMeasure_ae_pos _)
  have hmk : ∀ᵐ ω ∂P, ∀ i : ℕ, sample.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [hpos, hmk, sample_ae_nonconstant (toNatural_mapsTo hp) sample] with ω hpos hmk hne
  let y := fun i : Fin n ↦ sample.obs i ω
  have hxy : x n ω = y := funext fun i ↦ (hmk i).symm
  have hn' : 0 < n := by omega
  have hnc : ∃ i j : Fin n, y i ≠ y j := ⟨⟨0, hn'⟩, ⟨1, by omega⟩, hne⟩
  obtain ⟨hm, hmax⟩ := (UnivariateML.InverseGaussian.jointMLE hn' (fun i ↦ hpos i) hnc
    (UnivariateML.InverseGaussian.mean y,
      UnivariateML.InverseGaussian.shape y (UnivariateML.InverseGaussian.mean y))).mpr rfl
  have hraw_eq : raw n ω =
      !₂[UnivariateML.InverseGaussian.mean y,
        UnivariateML.InverseGaussian.shape y (UnivariateML.InverseGaussian.mean y)] := by
    simp [raw, shapeHat, μ, hxy]
  have hmem : raw n ω ∈ positiveQuadrant := hraw_eq.symm ▸ hm
  have hfit : m.estimate n ω = raw n ω := by simp [m, hmem]
  rw [hfit, hraw_eq]
  refine ⟨⟨rfl, UnivariateML.InverseGaussian.inverse_shape_at_mean hn'
    (fun i ↦ hpos i)⟩, ?_⟩
  refine ⟨hm, ?_⟩
  intro q hq
  simp only [mem_ofPred_eq, sampleLogLikelihood_eq]
  exact hmax (a := (q 0, q 1)) hq


@[expose] noncomputable def directionStatistic (h : V) (x : ℝ) : ℝ :=
  -h 0 * x / 2 - h 1 * x⁻¹ / 2

private theorem line_logDensity (p h : V) (t x : ℝ) :
    naturalLogDensity x (p + t • h) + logPartition (p + t • h) =
      naturalLogDensity x p + logPartition p + t * directionStatistic h x := by
  simp only [naturalLogDensity, directionStatistic, PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
  ring

theorem exponential_tilt {p h : V} {t : ℝ} (hz : p + t • h ∈ positiveQuadrant) :
    Integrable (fun x ↦ Real.exp (t * directionStatistic h x)) (naturalMeasure p) ∧
    (∫ x, Real.exp (t * directionStatistic h x) ∂naturalMeasure p) =
      Real.exp (logPartition (p + t • h) - logPartition p) := by
  let z := p + t • h
  let c := logPartition z - logPartition p
  let ρ := volume.restrict (Ioi (0 : ℝ))
  let pdf (q : V) (x : ℝ) := ENNReal.ofReal (Real.exp (naturalLogDensity x q))
  have hpdf (q : V) : Measurable (pdf q) := by dsimp [pdf, naturalLogDensity]; fun_prop
  have hm : Measurable (fun x ↦ Real.exp (t * directionStatistic h x)) := by
    unfold directionStatistic
    fun_prop
  have hlin : (∫⁻ x, ENNReal.ofReal (Real.exp (t * directionStatistic h x)) ∂naturalMeasure p) =
      ENNReal.ofReal (Real.exp c) := by
    rw [naturalMeasure, lintegral_withDensity_eq_lintegral_mul _ (hpdf p) hm.ennreal_ofReal]
    have he (x : ℝ) : pdf p x * ENNReal.ofReal (Real.exp (t * directionStatistic h x)) =
        ENNReal.ofReal (Real.exp c) * pdf z x := by
      simp only [pdf, ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
      congr 2
      dsimp [c, z]
      linarith only [line_logDensity p h t x]
    simp_rw [Pi.mul_apply, he]
    have hmass : (∫⁻ x, pdf z x ∂ρ) = 1 := by
      have hmass := (isProbabilityMeasure_naturalMeasure hz).measure_univ
      rwa [naturalMeasure, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ] at hmass
    rw [lintegral_const_mul _ (hpdf z), hmass, mul_one]
  have hpos : 0 ≤ᵐ[naturalMeasure p] fun x ↦ Real.exp (t * directionStatistic h x) :=
    ae_of_all _ fun _ ↦ (Real.exp_pos _).le
  refine ⟨⟨hm.aestronglyMeasurable, ?_⟩, ?_⟩
  · rw [hasFiniteIntegral_iff_ofReal hpos, hlin]
    exact ENNReal.ofReal_lt_top
  · rw [integral_eq_lintegral_of_nonneg_ae hpos hm.aestronglyMeasurable, hlin,
      ENNReal.toReal_ofReal (Real.exp_pos _).le]

theorem directional_partition_moments {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    MemLp (directionStatistic h) 2 (naturalMeasure p) ∧
    deriv (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      (∫ x, directionStatistic h x ∂naturalMeasure p) ∧
    iteratedDeriv 2 (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      Var[directionStatistic h; naturalMeasure p] := by
  let ν := naturalMeasure p
  let _ := isProbabilityMeasure_naturalMeasure hp
  have hline : Continuous (fun t : ℝ ↦ p + t • h) := by fun_prop
  have hmem : ∀ᶠ t : ℝ in 𝓝 0, p + t • h ∈ positiveQuadrant :=
    (isOpen_positiveQuadrant.preimage hline).mem_nhds (by simpa using hp)
  have hint : 0 ∈ interior (integrableExpSet (directionStatistic h) ν) :=
    mem_interior_iff_mem_nhds.mpr (hmem.mono fun _ ht ↦ (exponential_tilt ht).1)
  have hcg : cgf (directionStatistic h) ν =ᶠ[𝓝 0]
      (fun t : ℝ ↦ logPartition (p + t • h) - logPartition p) := by
    filter_upwards [hmem] with t ht
    rw [cgf, mgf, (exponential_tilt ht).2, Real.log_exp]
  have h₂ : MemLp (directionStatistic h) 2 ν := memLp_of_mem_interior_integrableExpSet hint 2
  have hmean := hcg.deriv_eq
  rw [deriv_cgf_zero hint, deriv_sub_const] at hmean
  have hvar := hcg.iteratedDeriv_eq 2
  rw [iteratedDeriv_two_cgf_eq_integral hint, iteratedDeriv_succ, iteratedDeriv_one] at hvar
  have hderiv : deriv (fun t : ℝ ↦ logPartition (p + t • h) - logPartition p) =
      deriv (fun t : ℝ ↦ logPartition (p + t • h)) := funext fun _ ↦ deriv_sub_const _
  rw [hderiv, deriv_cgf_zero hint] at hvar
  simp [Measure.real] at hvar
  refine ⟨h₂, by simpa [Measure.real, ν] using hmean.symm, ?_⟩
  rw [iteratedDeriv_succ, iteratedDeriv_one, variance_eq_integral h₂.aemeasurable]
  exact hvar.symm


@[expose] noncomputable def naturalInformation (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  let r := Real.sqrt (p 0 * p 1)
  !![p 1 ^ 2 / (4 * r ^ 3), -(1 / (4 * r));
     -(1 / (4 * r)), 1 / (2 * p 1 ^ 2) + p 0 ^ 2 / (4 * r ^ 3)]

private theorem naturalInformation_form {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    ⟪h, Matrix.toEuclideanCLM (𝕜 := ℝ) (naturalInformation p) h⟫ =
      (p 1 * h 0 - p 0 * h 1)^2 / (4 * (Real.sqrt (p 0 * p 1))^3) +
        h 1 ^ 2 / (2 * p 1 ^ 2) := by
  obtain ⟨ha, hb⟩ := hp
  let r := Real.sqrt (p 0 * p 1)
  have hr : 0 < r := Real.sqrt_pos.mpr (mul_pos ha hb)
  have hsq : r ^ 2 = p 0 * p 1 := Real.sq_sqrt (mul_pos ha hb).le
  rw [Matrix.inner_toEuclideanCLM]
  simp only [dotProduct, Matrix.mulVec, Fin.sum_univ_two]
  change h 0 * (p 1^2 / (4*r^3) * h 0 + -(1 / (4*r)) * h 1) +
    h 1 * (-(1 / (4*r)) * h 0 + (1 / (2*p 1^2) + p 0^2 / (4*r^3)) * h 1) =
    (p 1 * h 0 - p 0 * h 1)^2 / (4*r^3) + h 1^2 / (2*p 1^2)
  field_simp
  ring_nf
  rw [hsq]
  ring

theorem naturalInformation_posDef {p : V} (hp : p ∈ positiveQuadrant) :
    (naturalInformation p).PosDef := by
  refine Matrix.PosDef.of_dotProduct_mulVec_pos ?_ ?_
  · ext i j
    fin_cases i <;> fin_cases j <;> rfl
  · intro h hh
    let v : V := WithLp.toLp 2 h
    change 0 < WithLp.ofLp v ⬝ᵥ naturalInformation p *ᵥ WithLp.ofLp v
    rw [← Matrix.inner_toEuclideanCLM, naturalInformation_form hp]
    obtain ⟨ha, hb⟩ := hp
    by_cases hz : v 1 = 0
    · have h₀ : v 0 ≠ 0 := by
        intro h₀
        apply hh
        ext i
        fin_cases i
        · exact h₀
        · exact hz
      rw [hz]
      simp only [mul_zero, sub_zero, zero_pow (by decide : (2 : ℕ) ≠ 0), zero_div, add_zero]
      exact div_pos (sq_pos_of_ne_zero (mul_ne_zero hb.ne' h₀)) (by positivity)
    · exact add_pos_of_nonneg_of_pos (by positivity)
        (div_pos (sq_pos_of_ne_zero hz) (by positivity))

private theorem hasDerivAt_partition {p h : V} {t : ℝ} (ht : p + t • h ∈ positiveQuadrant) :
    HasDerivAt (fun s : ℝ ↦ logPartition (p + s • h))
      (-(h 1 / (2 * (p 1 + t * h 1))) -
        (h 0 * (p 1 + t * h 1) + (p 0 + t * h 0) * h 1) /
          (2 * Real.sqrt ((p 0 + t * h 0) * (p 1 + t * h 1)))) t := by
  have h₀ := (hasDerivAt_const t (p 0)).fun_add ((hasDerivAt_id t).mul_const (h 0))
  have h₁ := (hasDerivAt_const t (p 1)).fun_add ((hasDerivAt_id t).mul_const (h 1))
  obtain ⟨ha, hb⟩ := ht
  change 0 < p 0 + t * h 0 at ha
  change 0 < p 1 + t * h 1 at hb
  convert ((hasDerivAt_const t (Real.log (2 * Real.pi) / 2)).sub
    ((h₁.log hb.ne').div_const 2)).sub ((h₀.mul h₁).sqrt (mul_pos ha hb).ne') using 1
  · rfl
  · simp only [Pi.mul_apply, id_eq, one_mul, zero_add, zero_sub, div_div]
    ring

private theorem iteratedDeriv_two_partition {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    iteratedDeriv 2 (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      ⟪h, Matrix.toEuclideanCLM (𝕜 := ℝ) (naturalInformation p) h⟫ := by
  let a := p 0
  let b := p 1
  let u := h 0
  let v := h 1
  let r := Real.sqrt (a * b)
  obtain ⟨ha, hb⟩ := hp
  have hr : 0 < r := Real.sqrt_pos.mpr (mul_pos ha hb)
  have hrs : r ^ 2 = a * b := Real.sq_sqrt (mul_pos ha hb).le
  have hcont : Continuous (fun t : ℝ ↦ p + t • h) := by fun_prop
  have hh : ∀ᶠ t : ℝ in 𝓝 0, p + t • h ∈ positiveQuadrant :=
    (isOpen_positiveQuadrant.preimage hcont).mem_nhds (by simpa [positiveQuadrant] using ⟨ha, hb⟩)
  let d (t : ℝ) := -(v / (2 * (b + t * v))) -
    (u * (b + t * v) + (a + t * u) * v) / (2 * Real.sqrt ((a + t * u) * (b + t * v)))
  have he : deriv (fun t : ℝ ↦ logPartition (p + t • h)) =ᶠ[𝓝 0] d :=
    hh.mono fun _ ht ↦ (hasDerivAt_partition ht).deriv
  rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq, naturalInformation_form ⟨ha, hb⟩]
  have ha' : HasDerivAt (fun t : ℝ ↦ a + t * u) u 0 := by
    simpa using (hasDerivAt_const 0 a).fun_add ((hasDerivAt_id 0).mul_const u)
  have hb' : HasDerivAt (fun t : ℝ ↦ b + t * v) v 0 := by
    simpa using (hasDerivAt_const 0 b).fun_add ((hasDerivAt_id 0).mul_const v)
  have hbb : 2 * (b + (0 : ℝ) * v) ≠ 0 := by
    simpa [b] using mul_ne_zero (by norm_num : (2 : ℝ) ≠ 0) hb.ne'
  have hab : (a + (0 : ℝ) * u) * (b + (0 : ℝ) * v) ≠ 0 := by
    simpa [a, b] using mul_ne_zero ha.ne' hb.ne'
  have hrr : 2 * Real.sqrt ((a + (0 : ℝ) * u) * (b + (0 : ℝ) * v)) ≠ 0 := by
    simpa [r] using mul_ne_zero (by norm_num : (2 : ℝ) ≠ 0) hr.ne'
  have hder := (((hasDerivAt_const 0 v).fun_div (hb'.const_mul 2) hbb).neg).sub
    (((hb'.const_mul u).add (ha'.mul_const v)).fun_div
      (((ha'.mul hb').sqrt hab).const_mul 2) hrr)
  rw [show deriv d 0 = _ from hder.deriv]
  change _ = (b * u - a * v)^2 / (4 * r^3) + v^2 / (2 * b^2)
  simp only [Pi.add_apply, Pi.mul_apply, zero_mul, add_zero, zero_sub]
  change -(-(v * (2 * v)) / (2 * b)^2) -
      ((u * v + u * v) * (2 * r) - (u * b + a * v) * (2 * ((u * b + a * v) / (2 * r)))) /
        (2 * r)^2 = _
  have hb0 : b ≠ 0 := hb.ne'
  field_simp [hr.ne']
  ring_nf
  rw [hrs]
  ring

theorem directional_variance_eq {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    Var[directionStatistic h; naturalMeasure p] =
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (naturalInformation p) h, h⟫ := by
  rw [← (directional_partition_moments hp h).2.2, iteratedDeriv_two_partition hp,
    real_inner_comm]


private theorem contDiffAt_partition_line {p h : V} {t : ℝ}
    (hp : p + t • h ∈ positiveQuadrant) :
    ContDiffAt ℝ 2 (fun z : ℝ ↦ logPartition (p + z • h)) t := by
  obtain ⟨ha, hb⟩ := hp
  change 0 < p 0 + t * h 0 at ha
  change 0 < p 1 + t * h 1 at hb
  have h₀ : ContDiffAt ℝ 2 (fun z : ℝ ↦ p 0 + z * h 0) t := by fun_prop
  have h₁ : ContDiffAt ℝ 2 (fun z : ℝ ↦ p 1 + z * h 1) t := by fun_prop
  exact (contDiffAt_const.sub ((h₁.log hb.ne').div_const 2)).sub
    ((h₀.mul h₁).sqrt (mul_pos ha hb).ne')

theorem partition_rootN_expansion {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) *
      (logPartition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - logPartition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ x, directionStatistic h x ∂naturalMeasure p))
      atTop (𝓝 (Var[directionStatistic h; naturalMeasure p] / 2)) := by
  let f (t : ℝ) := logPartition (p + t • h)
  let s := {t : ℝ | p + t • h ∈ positiveQuadrant}
  have hs : IsOpen s := isOpen_positiveQuadrant.preimage (by fun_prop)
  have h0 : (0 : ℝ) ∈ s := by simpa [s] using hp
  have hcs : Convex ℝ s := by
    intro x hx y hy a b ha hb hab
    have hk := convex_positiveQuadrant (show p + x • h ∈ positiveQuadrant from hx)
      (show p + y • h ∈ positiveQuadrant from hy) ha hb hab
    change p + (a * x + b * y) • h ∈ positiveQuadrant
    convert hk using 1
    linear_combination (norm := module) -hab • p
  have hdiff : ContDiffOn ℝ 2 f s :=
    fun _ ht ↦ (contDiffAt_partition_line ht).contDiffWithinAt
  have hdiff0 : ContDiffAt ℝ 2 f 0 := contDiffAt_partition_line h0
  obtain ⟨_, hm, hv⟩ := directional_partition_moments hp h
  have htaylor (t : ℝ) : taylorWithinEval f 2 s 0 t =
      f 0 + t * (∫ x, directionStatistic h x ∂naturalMeasure p) +
        t ^ 2 / 2 * Var[directionStatistic h; naturalMeasure p] := by
    rw [taylorWithinEval_succ f 1 s 0 t, taylorWithinEval_succ f 0 s 0 t, taylor_within_zero_eval]
    norm_num only [Nat.cast_zero, Nat.cast_one, Nat.factorial_zero, Nat.factorial_one, zero_add,
      mul_one, pow_one, inv_one, one_mul, sub_zero, smul_eq_mul, iteratedDerivWithin_one]
    change deriv f 0 = _ at hm
    change iteratedDeriv 2 f 0 = _ at hv
    rw [derivWithin_of_isOpen hs h0, hm,
      iteratedDerivWithin_eq_iteratedDeriv hs.uniqueDiffOn hdiff0 h0, hv]
    ring
  have ht := taylor_tendsto hcs h0 hdiff
  simp_rw [htaylor] at ht
  have hroot : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hr := ht.comp (tendsto_nhdsWithin_iff.mpr ⟨hroot, hroot.eventually (hs.mem_nhds h0)⟩)
  have hr' := hr.add_const (Var[directionStatistic h; naturalMeasure p] / 2)
  simp only [zero_add] at hr'
  refine hr'.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hsq : ((Real.sqrt (n : ℝ))⁻¹) ^ 2 = (n : ℝ)⁻¹ := by
    rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _)]
  simp only [Function.comp_apply, sub_zero, smul_eq_mul, hsq, inv_inv, f, zero_smul, add_zero]
  field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne']
  ring

@[expose] noncomputable def naturalScore (p : V) (x : ℝ) : V :=
  !₂[-x / 2 - (∫ y, -y / 2 ∂naturalMeasure p),
     -x⁻¹ / 2 - (∫ y, -y⁻¹ / 2 ∂naturalMeasure p)]

private theorem score_projection {p : V} (hp : p ∈ positiveQuadrant) (h : V) (x : ℝ) :
    ⟪naturalScore p x, h⟫ = directionStatistic h x -
      ∫ y, directionStatistic h y ∂naturalMeasure p := by
  let _ := isProbabilityMeasure_naturalMeasure hp
  have h₀ : Integrable (fun y : ℝ ↦ -y / 2) (naturalMeasure p) := by
    have h := (directional_partition_moments hp !₂[1, 0]).1.integrable (by norm_num)
    exact h.congr (ae_of_all _ fun y ↦ by
      change - (1 : ℝ) * y / 2 - 0 * y⁻¹ / 2 = _
      ring)
  have h₁ : Integrable (fun y : ℝ ↦ -y⁻¹ / 2) (naturalMeasure p) := by
    have h := (directional_partition_moments hp !₂[0, 1]).1.integrable (by norm_num)
    exact h.congr (ae_of_all _ fun y ↦ by
      change - (0 : ℝ) * y / 2 - 1 * y⁻¹ / 2 = _
      ring)
  have he : directionStatistic h = fun y ↦ h 0 * (-y / 2) + h 1 * (-y⁻¹ / 2) := by
    funext y
    unfold directionStatistic
    ring
  rw [he, integral_add (h₀.const_mul _) (h₁.const_mul _), integral_const_mul, integral_const_mul]
  simp only [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, conj_trivial]
  change h 0 * (-x / 2 - _) + h 1 * (-x⁻¹ / 2 - _) = _
  ring

private theorem partition_remainder {p : V} (hp : p ∈ positiveQuadrant) (h : V) (x t : ℝ) :
    naturalLogDensity x p - naturalLogDensity x (p + t • h) + t * ⟪naturalScore p x, h⟫ =
      logPartition (p + t • h) - logPartition p -
        t * ∫ y, directionStatistic h y ∂naturalMeasure p := by
  rw [score_projection hp]
  linarith only [line_logDensity p h t x]

theorem hasDerivAt_naturalLogDensity {p : V} (hp : p ∈ positiveQuadrant) (x : ℝ) (h : V) :
    HasDerivAt (fun t : ℝ ↦ naturalLogDensity x (p + t • h)) ⟪naturalScore p x, h⟫ 0 := by
  have he : (fun t : ℝ ↦ naturalLogDensity x (p + t • h)) =
      fun t ↦ naturalLogDensity x p + logPartition p + t * directionStatistic h x -
        logPartition (p + t • h) := by
    funext t
    linarith only [line_logDensity p h t x]
  rw [he, score_projection hp]
  have hpart := (contDiffAt_partition_line (p := p) (h := h) (t := 0)
    (by simpa using hp)).differentiableAt (by norm_num)
  have hder := hpart.hasDerivAt
  rw [(directional_partition_moments hp h).2.1] at hder
  simpa using ((hasDerivAt_const 0 (naturalLogDensity x p + logPartition p)).fun_add
    ((hasDerivAt_id 0).mul_const (directionStatistic h x))).fun_sub hder

theorem regular_natural [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (naturalMeasure p)) :
    RegularConcaveLikelihood sample (parameter p hp) naturalLogDensity (naturalScore p)
      (naturalInformation p) := by
  let ν := naturalMeasure p
  let _ := isProbabilityMeasure_naturalMeasure hp
  refine
    { posDef := naturalInformation_posDef hp
      concave := naturalLogDensity_concave
      measurable_score := ?_
      square_integrable := ?_
      centered := ?_
      variance := ?_
      pointwise := ?_ }
  · apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · change Measurable (fun x : ℝ ↦ -x / 2 - _)
      fun_prop
    · change Measurable (fun x : ℝ ↦ -x⁻¹ / 2 - _)
      fun_prop
  · intro h
    simp_rw [score_projection hp]
    exact ((directional_partition_moments hp h).1).sub (memLp_const _)
  · intro h
    simp_rw [score_projection hp]
    rw [integral_sub ((directional_partition_moments hp h).1.integrable (by norm_num))
      (integrable_const _), integral_const]
    simp [Measure.real]
  · intro h
    simp_rw [score_projection hp]
    rw [variance_sub_const ((directional_partition_moments hp h).1.aestronglyMeasurable)]
    exact directional_variance_eq hp h
  · intro h
    let r (n : ℕ) :=
      logPartition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - logPartition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ y, directionStatistic h y ∂ν
    have hlim := partition_rootN_expansion hp h
    rw [directional_variance_eq hp] at hlim
    have hpconst : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (n : ℝ) * r n) atTop
        (fun _ ↦ ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (naturalInformation p) h, h⟫ / 2) :=
      tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ hlim)
    refine hpconst.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (Filter.EventuallyEq.rfl)
    change (n : ℝ) * r n = (∑ i ∈ Finset.range n, (naturalLogDensity (sample.obs i ω) p -
      naturalLogDensity (sample.obs i ω) (p + (Real.sqrt (n : ℝ))⁻¹ • h))) +
      ⟪normalizedScore sample (naturalScore p) n ω, h⟫
    rw [normalizedScore, real_inner_smul_left, sum_inner, Finset.mul_sum, ← Finset.sum_add_distrib]
    simp_rw [partition_remainder hp]
    simp [r, ν, nsmul_eq_mul]
    ring


@[expose] noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![p 1 / p 0 ^ 3, 0; 0, 1 / (2 * p 1 ^ 2)]

/-- Derivative of the map from natural to mean–shape coordinates, evaluated
at the natural parameter corresponding to p. -/
@[expose] noncomputable def meanShapeJacobian (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-(p 0 ^ 3 / (2 * p 1)), p 0 / (2 * p 1); 0, 1]

@[expose] noncomputable def naturalJacobian (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-(2 * p 1 / p 0 ^ 3), 1 / p 0 ^ 2; 0, 1]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)

theorem hasFDerivAt_toMeanShape {p : V} (hp : p ∈ positiveQuadrant) :
    HasFDerivAt toMeanShape (op (meanShapeJacobian p)) (toNatural p) := by
  obtain ⟨hm, hl⟩ := hp
  let q := toNatural p
  have hq : 0 < q 0 := by change 0 < p 1 / p 0 ^ 2; positivity
  have hr : 0 < q 1 / q 0 := by
    change 0 < p 1 / (p 1 / p 0 ^ 2)
    positivity
  have hs : Real.sqrt (q 1 / q 0) = p 0 :=
    congrArg (fun z : V ↦ z 0) (toMeanShape_toNatural ⟨hm, hl⟩)
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h₀ := (pr 0).hasFDerivAt (x := q)
    have h₁ := (pr 1).hasFDerivAt (x := q)
    have hi := (hasDerivAt_inv hq.ne').comp_hasFDerivAt q h₀
    have hdiv : HasFDerivAt (fun z : V ↦ z 1 / z 0)
        ((q 0)⁻¹ • pr 1 + q 1 • (-(q 0 ^ 2)⁻¹ • pr 0)) q := by
      change HasFDerivAt ((fun z : V ↦ z 1) * (fun z : V ↦ (z 0)⁻¹)) _ q
      rw [add_comm]
      exact h₁.mul hi
    have hder := hdiv.sqrt hr.ne'
    change HasFDerivAt (fun z : V ↦ Real.sqrt (z 1 / z 0)) _ q
    convert hder using 1
    apply ContinuousLinearMap.ext
    intro z
    rw [ContinuousLinearMap.comp_apply]
    change (op (meanShapeJacobian p) z) 0 = _
    rw [show (op (meanShapeJacobian p) z) 0 =
      (meanShapeJacobian p *ᵥ z.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    rw [Matrix.mulVec, dotProduct, Fin.sum_univ_two]
    change -(p 0 ^ 3 / (2 * p 1)) * z 0 + p 0 / (2 * p 1) * z 1 = _
    change _ = (1 / (2 * Real.sqrt (q 1 / q 0))) *
      ((q 0)⁻¹ * z 1 + q 1 * (-(q 0 ^ 2)⁻¹ * z 0))
    rw [hs]
    change _ = (1 / (2 * p 0)) *
      ((p 1 / p 0 ^ 2)⁻¹ * z 1 + p 1 * (-((p 1 / p 0 ^ 2) ^ 2)⁻¹ * z 0))
    field_simp
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ z 1) ((pr 1).comp (op (meanShapeJacobian p))) q
    have he : (pr 1).comp (op (meanShapeJacobian p)) = pr 1 := by
      apply ContinuousLinearMap.ext
      intro z
      change (op (meanShapeJacobian p) z) 1 = z 1
      rw [show (op (meanShapeJacobian p) z) 1 =
        (meanShapeJacobian p *ᵥ z.ofLp) 1 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [meanShapeJacobian, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
    rw [he]
    exact (pr 1).hasFDerivAt

private theorem jacobian_leftInverse {p : V} (hp : p ∈ positiveQuadrant) :
    naturalJacobian p * meanShapeJacobian p = 1 := by
  obtain ⟨hm, hl⟩ := hp
  rw [meanShapeJacobian, naturalJacobian, Matrix.mul_fin_two]
  ext i j
  fin_cases i <;> fin_cases j <;> simp <;> field_simp [hm.ne', hl.ne']
  norm_num

theorem meanShapeJacobian_inv {p : V} (hp : p ∈ positiveQuadrant) :
    (meanShapeJacobian p)⁻¹ = naturalJacobian p :=
  Matrix.inv_eq_left_inv (jacobian_leftInverse hp)

theorem targetInformation_eq {p : V} (hp : p ∈ positiveQuadrant) :
    Reparam.targetInformation (meanShapeJacobian p) (naturalInformation (toNatural p)) =
      information p := by
  have hm := hp.1
  have hl := hp.2
  have hr : Real.sqrt (toNatural p 0 * toNatural p 1) = p 1 / p 0 := by
    change Real.sqrt (p 1 / p 0 ^ 2 * p 1) = p 1 / p 0
    rw [show p 1 / p 0 ^ 2 * p 1 = (p 1 / p 0) ^ 2 by field_simp,
      Real.sqrt_sq (by positivity)]
  rw [Reparam.targetInformation, meanShapeJacobian_inv hp, naturalInformation, hr]
  change (naturalJacobian p)ᵀ *
    !![p 1 ^ 2 / (4 * (p 1 / p 0) ^ 3), -(1 / (4 * (p 1 / p 0)));
      -(1 / (4 * (p 1 / p 0))), 1 / (2 * p 1 ^ 2) + (p 1 / p 0 ^ 2) ^ 2 /
        (4 * (p 1 / p 0) ^ 3)] * naturalJacobian p = information p
  rw [show (naturalJacobian p)ᵀ = !![-(2 * p 1 / p 0 ^ 3), 0; 1 / p 0 ^ 2, 1] by
    ext i j
    fin_cases i <;> fin_cases j <;> rfl,
    naturalJacobian, Matrix.mul_fin_two, Matrix.mul_fin_two, information]
  ext i j
  fin_cases i <;> fin_cases j <;> simp <;> field_simp [hm.ne', hl.ne'] <;> ring_nf
  simp


theorem contDiffOn_toNatural : ContDiffOn ℝ 1 toNatural positiveQuadrant := by
  apply contDiffOn_piLp'
  intro i
  fin_cases i
  · change ContDiffOn ℝ 1 (fun z : V ↦ z 1 / z 0 ^ 2) positiveQuadrant
    apply ContDiffOn.div (by fun_prop) (by fun_prop)
    exact fun _ h ↦ pow_ne_zero _ h.1.ne'
  · change ContDiffOn ℝ 1 (fun z : V ↦ z 1) positiveQuadrant
    fun_prop

theorem contDiffOn_toMeanShape : ContDiffOn ℝ 1 toMeanShape positiveQuadrant := by
  apply contDiffOn_piLp'
  intro i
  fin_cases i
  · change ContDiffOn ℝ 1 (fun z : V ↦ Real.sqrt (z 1 / z 0)) positiveQuadrant
    apply ContDiffOn.sqrt
    · exact ContDiffOn.div (by fun_prop) (by fun_prop) (fun _ h ↦ h.1.ne')
    · exact fun _ h ↦ (div_pos h.2 h.1).ne'
  · change ContDiffOn ℝ 1 (fun z : V ↦ z 1) positiveQuadrant
    fun_prop

theorem hasFDerivAt_toNatural {p : V} (hp : p ∈ positiveQuadrant) :
    HasFDerivAt toNatural (op (naturalJacobian p)) p := by
  have hc := (contDiffOn_toNatural.continuousOn p hp).continuousAt
    (isOpen_positiveQuadrant.mem_nhds hp)
  have he : toMeanShape ∘ toNatural =ᶠ[𝓝 p] id :=
    eventually_of_mem (isOpen_positiveQuadrant.mem_nhds hp) fun _ hz ↦ toMeanShape_toNatural hz
  have hleft : Function.LeftInverse (op (naturalJacobian p)) (op (meanShapeJacobian p)) := by
    intro z
    rw [← mul_apply_eq_comp, ← map_mul, jacobian_leftInverse hp, map_one]
    rfl
  simpa using HasFDerivAt.of_comp_of_leftInverse hc (hasFDerivAt_toMeanShape hp)
    (hasFDerivAt_id p) he hleft

theorem hasFDerivAt_naturalLogDensity {p : V} (hp : p ∈ positiveQuadrant) (x : ℝ) :
    HasFDerivAt (naturalLogDensity x) (innerSL ℝ (naturalScore p x)) p := by
  have h₀ : DifferentiableAt ℝ (fun z : V ↦ z 0) p := (pr 0).differentiableAt
  have h₁ : DifferentiableAt ℝ (fun z : V ↦ z 1) p := (pr 1).differentiableAt
  have hlog := (h₁.log hp.2.ne').mul_const ((2 : ℝ)⁻¹)
  have hsqrt := (h₀.fun_mul h₁).sqrt (mul_pos hp.1 hp.2).ne'
  have hpart : DifferentiableAt ℝ logPartition p := by
    unfold logPartition
    simpa only [div_eq_mul_inv] using
      ((differentiableAt_const (Real.log (2 * Real.pi) / 2)).fun_sub hlog).fun_sub hsqrt
  have hx₀ := (h₀.mul_const x).mul_const ((2 : ℝ)⁻¹)
  have hx₁ := (h₁.mul_const x⁻¹).mul_const ((2 : ℝ)⁻¹)
  have hdiff : DifferentiableAt ℝ (naturalLogDensity x) p := by
    unfold naturalLogDensity
    simpa only [div_eq_mul_inv] using
      (((differentiableAt_const (-(3 / 2) * Real.log x)).fun_sub hx₀).fun_sub hx₁).fun_sub hpart
  have he : fderiv ℝ (naturalLogDensity x) p = innerSL ℝ (naturalScore p x) := by
    apply ContinuousLinearMap.ext
    intro h
    have hl : HasDerivAt (fun t : ℝ ↦ p + t • h) h 0 := by
      simpa using (hasDerivAt_const (0 : ℝ) p).fun_add ((hasDerivAt_id (0 : ℝ)).smul_const h)
    have hd := hdiff.hasFDerivAt.comp_hasDerivAt_of_eq 0 hl (by simp)
    exact hd.unique (hasDerivAt_naturalLogDensity hp x h)
  exact he ▸ hdiff.hasFDerivAt

/-- The derivative of the mean–shape log density and its directional Fisher information. -/
theorem fisher_information {p : V} (hp : p ∈ positiveQuadrant) :
    let score := fun x ↦ (op (naturalJacobian p)).adjoint (naturalScore (toNatural p) x)
    (∀ x > 0, HasFDerivAt (logDensity x) (innerSL ℝ (score x)) p) ∧
      ∀ h, Var[fun x ↦ ⟪score x, h⟫; measure p] = ⟪h, op (information p) h⟫ := by
  let q := toNatural p
  have hq : q ∈ positiveQuadrant := toNatural_mapsTo hp
  let _ := isProbabilityMeasure_naturalMeasure hq
  have hvariance (h : V) : Var[fun x ↦ ⟪naturalScore q x, h⟫; measure p] =
      ⟪h, op (naturalInformation q) h⟫ := by
    change Var[fun x ↦ ⟪naturalScore q x, h⟫; naturalMeasure q] = _
    rw [show ⟪h, op (naturalInformation q) h⟫ = ⟪op (naturalInformation q) h, h⟫
      from real_inner_comm _ _]
    simp_rw [score_projection hq]
    rw [variance_sub_const ((directional_partition_moments hq h).1.aestronglyMeasurable)]
    exact directional_variance_eq hq h
  have htransfer := Reparam.fisher_chain_rule
    (show HasFDerivAt toNatural (op (meanShapeJacobian p)⁻¹) p by
      rw [meanShapeJacobian_inv hp]
      exact hasFDerivAt_toNatural hp)
    (hasFDerivAt_naturalLogDensity hq) hvariance
  rw [targetInformation_eq hp, meanShapeJacobian_inv hp] at htransfer
  refine ⟨fun x hx ↦ (htransfer.1 x).congr_of_eventuallyEq ?_, htransfer.2⟩
  exact eventually_of_mem (isOpen_positiveQuadrant.mem_nhds hp) fun _ hz ↦
    logDensity_eq_natural hz hx

theorem meanShapeJacobian_isUnit {p : V} (hp : p ∈ positiveQuadrant) :
    IsUnit (meanShapeJacobian p) := by
  rw [Matrix.isUnit_iff_isUnit_det, meanShapeJacobian, Matrix.det_fin_two_of, mul_one, mul_zero,
    sub_zero, isUnit_iff_ne_zero]
  exact neg_ne_zero.mpr (div_ne_zero (pow_ne_zero _ hp.1.ne')
    (mul_ne_zero (by norm_num) hp.2.ne'))

theorem mle_limit [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (measure p)) (m : EstimatorSequence Ω V)
    (hm : ∀ n ω, m.estimate n ω ∈ positiveQuadrant)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (sampleLogLikelihood sample logDensity n ω)
      positiveQuadrant (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let q := toNatural p
  have hq : q ∈ positiveQuadrant := toNatural_mapsTo hp
  let mN : EstimatorSequence Ω V :=
    ⟨fun n ↦ toNatural ∘ m.estimate n, fun n ↦ measurable_toNatural.comp (m.measurable_estimate n)⟩
  have hsurj : SurjOn toNatural positiveQuadrant positiveQuadrant :=
    fun y hy ↦ ⟨toMeanShape y, toMeanShape_mapsTo hy, toNatural_toMeanShape hy⟩
  have hpos : ∀ᵐ ω ∂P, ∀ i : ℕ, 0 < sample.obs i ω := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
      (naturalMeasure_ae_pos _)
  have hmaxN : Tendsto (fun n ↦ P {ω | ¬ (mN.estimate n ω ∈ (parameter q hq).domain ∧
      IsMaxOn (sampleLogLikelihood sample naturalLogDensity n ω) (parameter q hq).domain
        (mN.estimate n ω))}) atTop (𝓝 0) := by
    apply hmax.congr
    intro n
    apply measure_congr
    filter_upwards [hpos] with ω hω
    have hlik : EqOn (sampleLogLikelihood sample logDensity n ω)
        (sampleLogLikelihood sample naturalLogDensity n ω ∘ toNatural) positiveQuadrant := by
      intro z hz
      exact Finset.sum_congr rfl (fun i _ ↦ logDensity_eq_natural hz (hω i))
    have hmem := toNatural_mapsTo (hm n ω)
    have hiff := Reparam.isMaxOn_iff_of_eqOn toNatural_mapsTo hsurj hlik (hm n ω)
    change (¬ IsMaxOn _ positiveQuadrant (m.estimate n ω)) ↔
      ¬ (toNatural (m.estimate n ω) ∈ positiveQuadrant ∧ IsMaxOn _ positiveQuadrant
        (toNatural (m.estimate n ω)))
    rw [and_iff_right hmem, hiff]
  let H : Reparam.ReparametrizedLikelihood sample (parameter q hq) naturalLogDensity
      (naturalScore q) (naturalInformation q) logDensity positiveQuadrant toMeanShape
      (meanShapeJacobian p) :=
    { regular := regular_natural hq sample
      mapsTo := toMeanShape_mapsTo
      surjOn := fun z hz ↦ ⟨toNatural z, toNatural_mapsTo hz, toMeanShape_toNatural hz⟩
      differentiable := hasFDerivAt_toMeanShape hp
      measurable := measurable_toMeanShape
      jacobian_isUnit := meanShapeJacobian_isUnit hp
      likelihood_eq := fun n ↦ hpos.mono fun ω hω z hz ↦
        Finset.sum_congr rfl fun i _ ↦
          (congrArg (naturalLogDensity (sample.obs i ω)) (toNatural_toMeanShape hz).symm).trans
            (logDensity_eq_natural (toMeanShape_mapsTo hz) (hω i)).symm }
  obtain ⟨_, hcons, he⟩ := H.mle_limit mN hmaxN
  have heq : (fun n ↦ toMeanShape ∘ mN.estimate n) = m.estimate := by
    funext n ω
    exact toMeanShape_toNatural (hm n ω)
  change Consistent P (fun n ↦ toMeanShape ∘ mN.estimate n) (toMeanShape q) at hcons
  change Efficient P (fun n ↦ toMeanShape ∘ mN.estimate n) (toMeanShape q)
    (Reparam.targetInformation (meanShapeJacobian p) (naturalInformation q)) at he
  rw [heq, toMeanShape_toNatural hp] at hcons he
  rw [targetInformation_eq hp] at he
  exact ⟨hcons, he⟩

/-- One measurable sequence realizes the closed-form mean–shape fit almost
surely for each sample size at least two and has the inverse-Fisher limit. -/
theorem exists_efficient_mle [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (measure p)) :
    ∃ m : EstimatorSequence Ω V,
      (∀ n ≥ 2, ∀ᵐ ω ∂P,
        (let x := fun i : Fin n ↦ sample.obs i ω
         m.estimate n ω 0 = UnivariateML.InverseGaussian.mean x ∧
         (m.estimate n ω 1)⁻¹ = (∑ i, (x i)⁻¹) / n -
          (UnivariateML.InverseGaussian.mean x)⁻¹) ∧
        m.estimate n ω ∈ positiveQuadrant ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n ω) positiveQuadrant (m.estimate n ω)) ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  obtain ⟨m, hm, hfit⟩ := exists_measurable_mle hp sample
  have hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (sampleLogLikelihood sample logDensity n ω)
      positiveQuadrant (m.estimate n ω)}) atTop (𝓝 0) := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [eventually_ge_atTop (2 : ℕ)] with n hn
    exact (ae_iff.mp ((hfit n hn).mono fun _ h ↦ h.2.2)).symm
  exact ⟨m, hfit, mle_limit hp sample m hm hmax⟩

end Asymptotics.InvGauss

end
