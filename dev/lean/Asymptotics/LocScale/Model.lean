module

public import Asymptotics.Reparam.Concave
public import Asymptotics.Convex.Expansion
public import UnivariateML.Generic.LocationScale
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.MeasureTheory.Measure.Haar.NormedSpace
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Location and scale in inverse-scale coordinates -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.LocScale

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "coord" => PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] def sourceDomain : Set V := {p | 0 < p 0}
@[expose] def domain : Set V := {p | 0 < p 1}

@[expose] noncomputable def toSource (p : V) : V := !₂[(p 1)⁻¹, p 0 / p 1]
@[expose] noncomputable def toLocationScale (q : V) : V := !₂[q 1 / q 0, (q 0)⁻¹]

theorem toSource_mapsTo : MapsTo toSource domain sourceDomain :=
  fun p hp ↦ show 0 < (p 1)⁻¹ from inv_pos.mpr (show 0 < p 1 from hp)

theorem toLocationScale_mapsTo : MapsTo toLocationScale sourceDomain domain :=
  fun q hq ↦ show 0 < (q 0)⁻¹ from inv_pos.mpr (show 0 < q 0 from hq)

theorem toSource_toLocationScale {q : V} (hq : q ∈ sourceDomain) :
    toSource (toLocationScale q) = q := by
  have h : 0 < q 0 := hq
  ext i
  fin_cases i
  · exact inv_inv _
  · change q 1 / q 0 / (q 0)⁻¹ = q 1
    field_simp

theorem toLocationScale_toSource {p : V} (hp : p ∈ domain) :
    toLocationScale (toSource p) = p := by
  have h : 0 < p 1 := hp
  ext i
  fin_cases i
  · change p 0 / p 1 / (p 1)⁻¹ = p 0
    field_simp
  · exact inv_inv _

theorem measurable_toSource : Measurable toSource := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact (coord 1).measurable.inv
  · exact (coord 0).measurable.div (coord 1).measurable

theorem measurable_toLocationScale : Measurable toLocationScale := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact (coord 1).measurable.div (coord 0).measurable
  · exact (coord 0).measurable.inv

@[expose] def sourcePoint (q : V) (hq : q ∈ sourceDomain) : InteriorPoint V :=
  ⟨sourceDomain, isOpen_lt continuous_const (coord 0), q, hq⟩

/-- The base density is `exp (-g)`. -/
@[expose] noncomputable def sourceLogDensity (g : ℝ → ℝ) (x : ℝ) (q : V) : ℝ :=
  Real.log (q 0) - g (q 0 * x - q 1)

@[expose] noncomputable def logDensity (g : ℝ → ℝ) (x : ℝ) (p : V) : ℝ :=
  -Real.log (p 1) - g ((x - p 0) / p 1)

theorem likelihood_eq (g : ℝ → ℝ) (x : ℝ) {q : V} (hq : q ∈ sourceDomain) :
    sourceLogDensity g x q = logDensity g x (toLocationScale q) := by
  have h : 0 < q 0 := hq
  change _ = -Real.log (q 0)⁻¹ - g ((x - q 1 / q 0) / (q 0)⁻¹)
  rw [Real.log_inv, neg_neg]
  unfold sourceLogDensity
  congr 1
  field_simp

private def pairMap : V →ₗ[ℝ] ℝ × ℝ where
  toFun q := (q 0, q 1)
  map_add' _ _ := rfl
  map_smul' _ _ := rfl

theorem sourceLogDensity_concave {g : ℝ → ℝ} (hg : ConvexOn ℝ univ g) (x : ℝ) :
    ConcaveOn ℝ sourceDomain (sourceLogDensity g x) := by
  have h := (UnivariateML.LocationScale.concave_inverseLogLik hg
    (fun _ : Fin 1 ↦ x)).comp_linearMap pairMap
  convert h using 1
  · ext q
    change (0 < q 0) ↔ ((0 < q 0) ∧ (q 1 ∈ (univ : Set ℝ)))
    simp
  · funext q
    rw [Function.comp_apply, UnivariateML.LocationScale.inverseLogLik, Fin.sum_univ_one]
    rfl

@[expose] noncomputable def jacobian (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-(q 1 / q 0 ^ 2), (q 0)⁻¹; -(q 0 ^ 2)⁻¹, 0]

theorem jacobian_isUnit {q : V} (hq : q ∈ sourceDomain) : IsUnit (jacobian q) := by
  have h : 0 < q 0 := hq
  rw [Matrix.isUnit_iff_isUnit_det, jacobian, Matrix.det_fin_two_of, mul_zero, zero_sub,
    isUnit_iff_ne_zero]
  exact neg_ne_zero.mpr (mul_ne_zero (inv_ne_zero h.ne') (neg_ne_zero.mpr
    (inv_ne_zero (pow_ne_zero _ h.ne'))))

theorem hasFDerivAt_toLocationScale {q : V} (hq : q ∈ sourceDomain) :
    HasFDerivAt toLocationScale (op (jacobian q)) q := by
  have h : 0 < q 0 := hq
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  have hi := (hasDerivAt_inv h.ne').comp_hasFDerivAt q ((pr 0).hasFDerivAt (x := q))
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ z 1 / z 0) ((pr 0).comp (op (jacobian q))) q
    simp only [div_eq_mul_inv]
    have hd : HasFDerivAt (fun z : V ↦ z 1 * (z 0)⁻¹) _ q :=
      ((pr 1).hasFDerivAt (x := q)).mul hi
    convert hd using 1
    ext z
    rw [ContinuousLinearMap.comp_apply]
    change (op (jacobian q) z) 0 = _
    rw [show (op (jacobian q) z) 0 = (jacobian q *ᵥ z.ofLp) 0 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [Matrix.mulVec, dotProduct, Fin.sum_univ_two, jacobian, div_eq_mul_inv]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ (z 0)⁻¹) ((pr 1).comp (op (jacobian q))) q
    have hd : HasFDerivAt (fun z : V ↦ (z 0)⁻¹) _ q := hi
    convert hd using 1
    ext z
    rw [ContinuousLinearMap.comp_apply]
    change (op (jacobian q) z) 1 = _
    rw [show (op (jacobian q) z) 1 = (jacobian q *ᵥ z.ofLp) 1 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [Matrix.mulVec, dotProduct, Fin.sum_univ_two, jacobian]

/-- Observation law at a positive scale for a normalized base loss `g`. -/
@[expose] noncomputable def law (g : ℝ → ℝ) (p : V) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (Real.exp (logDensity g x p)))

theorem exp_logDensity {p : V} (hp : p ∈ domain) (g : ℝ → ℝ) (x : ℝ) :
    Real.exp (logDensity g x p) = (p 1)⁻¹ * Real.exp (-g ((x - p 0) / p 1)) := by
  have h : 0 < p 1 := hp
  rw [logDensity, sub_eq_add_neg, Real.exp_add, Real.exp_neg, Real.exp_log h]

/-- Expectations of standardized observations are integrals against the base density. -/
theorem integral_standardized {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : Continuous g) (F : ℝ → ℝ) :
    (∫ x, F ((x - p 0) / p 1) ∂law g p) =
      ∫ z, Real.exp (-g z) * F z := by
  have h : 0 < p 1 := hp
  have hd : Measurable (fun x ↦ ENNReal.ofReal (Real.exp (logDensity g x p))) := by
    unfold logDensity
    fun_prop
  rw [law, integral_withDensity_eq_integral_toReal_smul hd
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  let f := fun z : ℝ ↦ Real.exp (-g z) * F z
  simp_rw [ENNReal.toReal_ofReal (Real.exp_pos _).le, exp_logDensity hp, smul_eq_mul, mul_assoc]
  change (∫ x : ℝ, (p 1)⁻¹ * f ((x - p 0) / p 1)) = _
  rw [integral_const_mul, integral_sub_right_eq_self
    (μ := volume) (fun x : ℝ ↦ f (x / p 1)) (p 0),
    Measure.integral_comp_div f, abs_of_pos h, smul_eq_mul, ← mul_assoc,
    inv_mul_cancel₀ h.ne', one_mul]

theorem isProbabilityMeasure_law {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : Continuous g) (hbase : Integrable (fun z ↦ Real.exp (-g z)))
    (hnorm : (∫ z, Real.exp (-g z)) = 1) : IsProbabilityMeasure (law g p) := by
  have hs : Integrable (fun x : ℝ ↦ Real.exp (logDensity g x p)) := by
    simp_rw [exp_logDensity hp]
    exact ((hbase.comp_div (show 0 < p 1 from hp).ne').comp_sub_right (p 0)).const_mul _
  have he : (∫ x, Real.exp (logDensity g x p)) = 1 := by
    have h := integral_standardized hp hg (fun _ ↦ 1)
    have hm : (∫ x, (1 : ℝ) ∂law g p) =
        ∫ x, Real.exp (logDensity g x p) := by
      rw [law, integral_withDensity_eq_integral_toReal_smul (by
        unfold logDensity
        fun_prop) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
      simp [ENNReal.toReal_ofReal (Real.exp_pos _).le]
    simpa [hnorm, hm] using h
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hs (ae_of_all _ fun _ ↦ (Real.exp_pos _).le),
    he, ENNReal.ofReal_one]

/-- Score in inverse-scale coordinates, with `g` the negative log density. -/
@[expose] noncomputable def sourceScore (g : ℝ → ℝ) (q : V) (x : ℝ) : V :=
  !₂[(q 0)⁻¹ - x * deriv g (q 0 * x - q 1), deriv g (q 0 * x - q 1)]

/-- Score in location and scale coordinates. -/
@[expose] noncomputable def score (g : ℝ → ℝ) (p : V) (x : ℝ) : V :=
  let z := (x - p 0) / p 1
  !₂[deriv g z / p 1, (z * deriv g z - 1) / p 1]

theorem hasFDerivAt_sourceLogDensity {g : ℝ → ℝ} {q : V} (hq : q ∈ sourceDomain)
    (hg : Differentiable ℝ g) (x : ℝ) :
    HasFDerivAt (sourceLogDensity g x) (innerSL ℝ (sourceScore g q x)) q := by
  have h : 0 < q 0 := hq
  have h₀ := (pr 0).hasFDerivAt (x := q)
  have h₁ := (pr 1).hasFDerivAt (x := q)
  have hr := (h₀.mul_const x).sub h₁
  have hl := (Real.hasDerivAt_log h.ne').comp_hasFDerivAt q h₀
  have hd := (hg (q 0 * x - q 1)).hasDerivAt.comp_hasFDerivAt q hr
  have he : HasFDerivAt (sourceLogDensity g x) _ q := hl.sub hd
  convert he using 1
  apply ContinuousLinearMap.ext
  intro v
  simp [sourceScore, PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply]
  ring

private noncomputable def inverseJacobian (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![0, -(p 1 ^ 2)⁻¹; (p 1)⁻¹, -(p 0 / p 1 ^ 2)]

private theorem inverseJacobian_eq {p : V} (hp : p ∈ domain) :
    (jacobian (toSource p))⁻¹ = inverseJacobian p := by
  have h : 0 < p 1 := hp
  have h₀ : (toSource p) 0 = (p 1)⁻¹ := rfl
  have h₁ : (toSource p) 1 = p 0 / p 1 := rfl
  have hx : jacobian (toSource p) * inverseJacobian p = 1 := by
    rw [jacobian, inverseJacobian, Matrix.mul_fin_two, Matrix.one_fin_two]
    ext i j
    fin_cases i <;> fin_cases j <;>
      simp only [Fin.isValue, Fin.zero_eta, Fin.mk_one, Matrix.of_apply, Matrix.cons_val',
        Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val_fin_one, mul_zero, zero_add,
        mul_neg, neg_mul, neg_neg, zero_mul, add_zero, neg_zero, h₀, h₁, inv_inv] <;>
      field_simp
    ring
  have hu := (Matrix.isUnit_iff_isUnit_det _).mp (jacobian_isUnit (toSource_mapsTo hp))
  calc
    _ = (jacobian (toSource p))⁻¹ * (jacobian (toSource p) * inverseJacobian p) := by simp [hx]
    _ = _ := by rw [← mul_assoc, Matrix.nonsing_inv_mul _ hu, one_mul]

private theorem sourceScore_projection {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (x : ℝ) (v : V) :
    ⟪score g p x, v⟫ =
      ⟪sourceScore g (toSource p) x, op (jacobian (toSource p))⁻¹ v⟫ := by
  have h : 0 < p 1 := hp
  rw [inverseJacobian_eq hp]
  simp only [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, score, sourceScore]
  simp [inverseJacobian, Matrix.mulVec, dotProduct, Fin.sum_univ_two, toSource]
  field_simp
  ring

/-- Source-coordinate score covariance. -/
@[expose] noncomputable def sourceInformation (g : ℝ → ℝ) (p : V) :
    Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ ∫ x, sourceScore g (toSource p) x i * sourceScore g (toSource p) x j ∂law g p

/-- Information obtained from the source score by the inverse Jacobian. -/
@[expose] noncomputable def information (g : ℝ → ℝ) (p : V) :
    Matrix (Fin 2) (Fin 2) ℝ :=
  Reparam.targetInformation (jacobian (toSource p)) (sourceInformation g p)

/-- Variance of each location-scale score projection is the Fisher quadratic form. -/
theorem fisher_information {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    (v : V) :
    Var[fun x ↦ ⟪score g p x, v⟫; law g p] = ⟪op (information g p) v, v⟫ := by
  simp_rw [sourceScore_projection hp]
  rw [hs.variance, information, Reparam.targetInformation]
  simp only [map_mul]
  rw [show (op ((jacobian (toSource p))⁻¹)ᵀ) = (op (jacobian (toSource p))⁻¹).adjoint by
    rw [← ContinuousLinearMap.star_eq_adjoint, ← map_star]
    rfl]
  simp only [mul_apply_eq_comp, ContinuousLinearMap.adjoint_inner_left]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Sufficient one-observation moments for the concave route at a fixed truth.
The remainder is evaluated at root-sample-size displacements. -/
structure RemainderMoments (g : ℝ → ℝ) (p : V) : Prop where
  measurable_remainder : ∀ (h : V) (n : ℕ), Measurable
    (likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
      ((Real.sqrt (n : ℝ))⁻¹ • h))
  square_integrable : ∀ (h : V) (n : ℕ), MemLp
    (likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
      ((Real.sqrt (n : ℝ))⁻¹ • h)) 2 (law g p)
  mean_limit : ∀ h : V, Tendsto (fun n : ℕ ↦ (n : ℝ) *
    ∫ x, likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
      ((Real.sqrt (n : ℝ))⁻¹ • h) x ∂law g p)
    atTop (𝓝 (⟪op (sourceInformation g p) h, h⟫ / 2))
  variance_limit : ∀ h : V, Tendsto (fun n : ℕ ↦ (n : ℝ) *
    Var[likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
      ((Real.sqrt (n : ℝ))⁻¹ • h); law g p]) atTop (𝓝 0)

/-- Dominated convergence identifies the scaled mean, and the squared
envelope gives a variance bound of order `1 / n`. -/
theorem remainder_limits_of_envelope {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {R : ℕ → ℝ → ℝ} {B K : ℝ → ℝ}
    (hB : MemLp B 2 ν) (hR : ∀ n, Measurable (R n))
    (hbound : ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂ν, ‖(n : ℝ) * R n x‖ ≤ B x)
    (hpoint : ∀ᵐ x ∂ν, Tendsto (fun n : ℕ ↦ (n : ℝ) * R n x) atTop (𝓝 (K x)))
    (hint : ∀ n, MemLp (R n) 2 ν) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x, R n x ∂ν) atTop (𝓝 (∫ x, K x ∂ν)) ∧
      Tendsto (fun n : ℕ ↦ (n : ℝ) * Var[R n; ν]) atTop (𝓝 0) := by
  constructor
  · simp_rw [← integral_const_mul]
    exact tendsto_integral_filter_of_dominated_convergence B
      (Eventually.of_forall fun n ↦ (measurable_const.mul (hR n)).aestronglyMeasurable)
      hbound (hB.integrable (by norm_num)) hpoint
  · let c := ∫ x, B x ^ 2 ∂ν
    have hc := hB.integrable_sq
    have hzero : Tendsto (fun n : ℕ ↦ c / (n : ℝ)) atTop (𝓝 0) := by
      simpa only [div_eq_mul_inv, mul_zero, Function.comp_apply] using
        (tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).const_mul c
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hzero
    · exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg n) (variance_nonneg _ _)
    filter_upwards [hbound, eventually_gt_atTop (0 : ℕ)] with n hn hnpos
    have hpos : 0 < (n : ℝ) := by exact_mod_cast hnpos
    calc
      _ ≤ (n : ℝ) * ∫ x, R n x ^ 2 ∂ν := mul_le_mul_of_nonneg_left
        (variance_le_expectation_sq (hint n).aestronglyMeasurable) hpos.le
      _ = ∫ x, (n : ℝ) * R n x ^ 2 ∂ν := (integral_const_mul _ _).symm
      _ ≤ ∫ x, B x ^ 2 / (n : ℝ) ∂ν := by
        apply integral_mono_ae ((hint n).integrable_sq.const_mul _) (hc.div_const _)
        filter_upwards [hn] with x hx
        rw [le_div_iff₀ hpos]
        have h := pow_le_pow_left₀ (norm_nonneg _) hx 2
        rw [Real.norm_eq_abs, sq_abs, mul_pow] at h
        calc
          _ = (n : ℝ) ^ 2 * R n x ^ 2 := by ring
          _ ≤ _ := h
      _ = c / (n : ℝ) := integral_div _ _

/-- An (L^2) envelope for the scaled remainders suffices for the variance
bound, and dominated convergence supplies the mean limit. -/
theorem RemainderMoments.of_envelope {g : ℝ → ℝ} {p : V}
    [IsProbabilityMeasure (law g p)] {B K : V → ℝ → ℝ}
    (hB : ∀ v, MemLp (B v) 2 (law g p))
    (hR : ∀ (v : V) (n : ℕ), Measurable
      (likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
        ((Real.sqrt (n : ℝ))⁻¹ • v)))
    (hbound : ∀ (v : V), ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂law g p,
      ‖(n : ℝ) * likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p))
        (toSource p) ((Real.sqrt (n : ℝ))⁻¹ • v) x‖ ≤ B v x)
    (hpoint : ∀ (v : V), ∀ᵐ x ∂law g p,
      Tendsto (fun n : ℕ ↦ (n : ℝ) * likelihoodRemainder (sourceLogDensity g)
        (sourceScore g (toSource p)) (toSource p) ((Real.sqrt (n : ℝ))⁻¹ • v) x)
        atTop (𝓝 (K v x)))
    (hmean : ∀ v, (∫ x, K v x ∂law g p) = ⟪op (sourceInformation g p) v, v⟫ / 2)
    (hint : ∀ (v : V) (n : ℕ), MemLp
      (likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
        ((Real.sqrt (n : ℝ))⁻¹ • v)) 2 (law g p)) :
    RemainderMoments g p := by
  refine ⟨hR, hint, ?_, ?_⟩
  · intro v
    rw [← hmean v]
    exact (remainder_limits_of_envelope (hB v) (hR v) (hbound v) (hpoint v) (hint v)).1
  · intro v
    exact (remainder_limits_of_envelope (hB v) (hR v) (hbound v) (hpoint v) (hint v)).2

theorem regular {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : ConvexOn ℝ univ g) (sample : IIDSample P (law g p))
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    (hr : RemainderMoments g p) :
    RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p) where
  toScoreMoments := hs
  concave := sourceLogDensity_concave hg
  pointwise h := likelihood_pointwise_of_moments sample _ _ _ _
    (hr.measurable_remainder h) (hr.square_integrable h) (hr.mean_limit h) (hr.variance_limit h)

-- The chart formulas agree with mutually inverse maps even at the excluded
-- zero scale if the remaining coordinate is retained there.
private noncomputable def sourceTotal (p : V) : V :=
  if p 1 = 0 then !₂[0, p 0] else toSource p

private noncomputable def targetTotal (q : V) : V :=
  if q 0 = 0 then !₂[q 1, 0] else toLocationScale q

private theorem sourceTotal_eq {p : V} (hp : p ∈ domain) : sourceTotal p = toSource p :=
  ite_eq_right (show 0 < p 1 from hp).ne'

private theorem targetTotal_eq {q : V} (hq : q ∈ sourceDomain) :
    targetTotal q = toLocationScale q :=
  ite_eq_right (show 0 < q 0 from hq).ne'

private theorem targetTotal_sourceTotal (p : V) : targetTotal (sourceTotal p) = p := by
  by_cases hp : p 1 = 0
  · rw [sourceTotal, ite_eq_left hp, targetTotal, ite_eq_left (by rfl)]
    ext i
    fin_cases i
    · rfl
    · exact hp.symm
  · rw [sourceTotal, ite_eq_right hp, targetTotal,
      ite_eq_right (show (toSource p) 0 ≠ 0 from inv_ne_zero hp)]
    ext i
    fin_cases i
    · change p 0 / p 1 / (p 1)⁻¹ = p 0
      field_simp
    · exact inv_inv _

private theorem sourceTotal_mem (p : V) : sourceTotal p ∈ sourceDomain ↔ p ∈ domain := by
  by_cases hp : p 1 = 0
  · change sourceTotal p ∈ sourceDomain ↔ 0 < p 1
    rw [sourceTotal, ite_eq_left hp]
    change (0 : ℝ) < 0 ↔ 0 < p 1
    simp [hp]
  · rw [sourceTotal, ite_eq_right hp]
    exact (inv_pos : 0 < (p 1)⁻¹ ↔ 0 < p 1)

private theorem measurable_sourceTotal : Measurable sourceTotal := by
  apply Measurable.ite (measurableSet_eq_fun (coord 1).measurable measurable_const)
    _ measurable_toSource
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact measurable_const
  · exact (coord 0).measurable

private theorem measurable_targetTotal : Measurable targetTotal := by
  apply Measurable.ite (measurableSet_eq_fun (coord 0).measurable measurable_const)
    _ measurable_toLocationScale
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact (coord 1).measurable
  · exact measurable_const

theorem mle_limit_of_regular {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law g p))
    (hregular : RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity g) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information g p) := by
  let q := toSource p
  have hq : q ∈ sourceDomain := toSource_mapsTo hp
  have hmap : MapsTo targetTotal sourceDomain domain := fun z hz ↦
    (targetTotal_eq hz).symm ▸ toLocationScale_mapsTo hz
  have hsurj : SurjOn targetTotal sourceDomain domain := fun z hz ↦
    ⟨sourceTotal z, (sourceTotal_mem z).mpr hz, targetTotal_sourceTotal z⟩
  let ms : EstimatorSequence Ω V :=
    ⟨fun n ↦ sourceTotal ∘ m.estimate n,
      fun n ↦ measurable_sourceTotal.comp (m.measurable_estimate n)⟩
  have hlik (n : ℕ) (ω : Ω) : EqOn (sampleLogLikelihood sample (sourceLogDensity g) n ω)
      (sampleLogLikelihood sample (logDensity g) n ω ∘ targetTotal) sourceDomain := by
    intro z hz
    rw [Function.comp_apply, targetTotal_eq hz]
    exact Finset.sum_congr rfl fun _ _ ↦ likelihood_eq g _ hz
  have hmaxs : MaximizesInProbability sample (sourceLogDensity g) sourceDomain ms := by
    apply hmax.congr
    intro n
    congr 1
    ext ω
    change (¬ (m.estimate n ω ∈ domain ∧ IsMaxOn _ domain (m.estimate n ω))) ↔
      ¬ (sourceTotal (m.estimate n ω) ∈ sourceDomain ∧
        IsMaxOn _ sourceDomain (sourceTotal (m.estimate n ω)))
    rw [sourceTotal_mem]
    apply not_congr
    apply and_congr_right
    intro hm
    rw [Reparam.isMaxOn_iff_of_eqOn hmap hsurj (hlik n ω) ((sourceTotal_mem _).mpr hm),
      targetTotal_sourceTotal]
  let H : Reparam.ReparametrizedLikelihood sample (sourcePoint q hq)
      (sourceLogDensity g) (sourceScore g q) (sourceInformation g p)
      (logDensity g) domain targetTotal (jacobian q) :=
    ⟨hregular, hmap, hsurj,
      (hasFDerivAt_toLocationScale hq).congr_of_eventuallyEq
        (Filter.Eventually.mono ((sourcePoint q hq).isOpen_domain.mem_nhds hq)
          (fun _ hz ↦ targetTotal_eq hz)),
      measurable_targetTotal, jacobian_isUnit hq, fun n ↦ ae_of_all P (hlik n)⟩
  obtain ⟨_, hc, he⟩ := H.mle_limit ms hmaxs
  have heq : (fun n ↦ targetTotal ∘ ms.estimate n) = m.estimate :=
    funext fun n ↦ funext fun ω ↦ targetTotal_sourceTotal (m.estimate n ω)
  change Consistent P (fun n ↦ targetTotal ∘ ms.estimate n) (targetTotal q) at hc
  change Efficient P (fun n ↦ targetTotal ∘ ms.estimate n) (targetTotal q)
    (information g p) at he
  rw [heq, targetTotal_eq hq, toLocationScale_toSource hp] at hc he
  exact ⟨hc, he⟩

theorem mle_limit {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : ConvexOn ℝ univ g) (sample : IIDSample P (law g p))
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    (hr : RemainderMoments g p) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity g) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information g p) :=
  mle_limit_of_regular hp sample (regular hp hg sample hs hr) m hmax

end Asymptotics.LocScale

end
