module

public import Asymptotics.ExpFamily.Coordinates
public import Mathlib.Probability.Distributions.Gamma
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Hnorm maximum likelihood with held location and positive scale -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.ExpFamily.Hnorm

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def embed (r : ℝ) : V := WithLp.toLp 2 (fun _ ↦ r)

private theorem embed_apply (r : ℝ) (i : Fin 1) : embed r i = r := rfl

private noncomputable def statistic (mu x : ℝ) : V := embed (-((x - mu)^2 / 2))

private theorem statistic_inner (mu x : ℝ) (p : V) :
    ⟪statistic mu x, p⟫ = -(p 0 * ((x - mu)^2 / 2)) := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic, embed_apply]

@[expose] def domain : Set V := {p | 0 < p 0}

private noncomputable def gammaCarrier (t : ℝ) : ℝ≥0∞ :=
  ENNReal.ofReal (t ^ (-(1 / 2) : ℝ) / Real.Gamma (1 / 2))

private noncomputable def carrier (mu : ℝ) : Measure ℝ :=
  ((volume.restrict (Ioi 0)).withDensity gammaCarrier).map
    (fun t : ℝ ↦ mu + Real.sqrt (2 * t))

private theorem normalized_carrier (mu : ℝ) (p : V) (hp : p ∈ domain) :
    (∫⁻ x, ENNReal.ofReal (Real.exp (⟪statistic mu x, p⟫ -
      -(1 / 2) * Real.log (p 0))) ∂carrier mu) = 1 := by
  have hp0 : 0 < p 0 := hp
  have hf : Measurable (fun x : ℝ ↦ ENNReal.ofReal
      (Real.exp (⟪statistic mu x, p⟫ - -(1 / 2) * Real.log (p 0)))) := by
    simp_rw [statistic_inner]
    fun_prop
  have hg : Measurable gammaCarrier := by unfold gammaCarrier; fun_prop
  have hs : Measurable (fun t : ℝ ↦ mu + Real.sqrt (2 * t)) := by fun_prop
  rw [carrier, lintegral_map hf hs]
  change (∫⁻ t, ((fun x : ℝ ↦ ENNReal.ofReal (Real.exp (⟪statistic mu x, p⟫ -
    -(1 / 2) * Real.log (p 0)))) ∘ (fun x : ℝ ↦ mu + Real.sqrt (2 * x))) t
      ∂(volume.restrict (Ioi 0)).withDensity gammaCarrier) = 1
  rw [lintegral_withDensity_eq_lintegral_mul _ hg (hf.comp hs)]
  calc
    _ = ∫⁻ x, gammaPDF (1 / 2) (p 0) x ∂volume.restrict (Ioi 0) := by
      apply lintegral_congr_ae
      filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with x (hx : 0 < x)
      rw [Pi.mul_apply, Function.comp_apply, statistic_inner, add_sub_cancel_left,
        Real.sq_sqrt (by positivity),
        show 2 * x / 2 = x by ring, gammaCarrier, ← ENNReal.ofReal_mul (by
          exact div_nonneg (Real.rpow_nonneg hx.le _) (Real.Gamma_pos_of_pos (by norm_num)).le),
        gammaPDF, gammaPDFReal, ite_eq_left hx.le]
      congr 1
      rw [show (1 / 2 : ℝ) - 1 = -(1 / 2) by norm_num,
        show -(p 0 * x) - -(1 / 2) * Real.log (p 0) =
          Real.log (p 0) * (1 / 2) + -(p 0 * x) by ring, Real.exp_add,
        ← Real.rpow_def_of_pos hp0]
      ring
    _ = ∫⁻ x, gammaPDF (1 / 2) (p 0) x ∂volume := by
      rw [← lintegral_indicator measurableSet_Ioi]
      apply lintegral_congr_ae
      filter_upwards [(volume : Measure ℝ).ae_ne 0] with x hx0
      by_cases hx : 0 < x
      · rw [indicator_of_mem hx]
      · rw [indicator_of_notMem hx, gammaPDF_of_neg (lt_of_le_of_ne (le_of_not_gt hx) hx0)]
    _ = 1 := lintegral_gammaPDF_eq_one (by norm_num) hp

noncomputable def model (mu : ℝ) : Model ℝ 1 where
  base := carrier mu
  statistic := statistic mu
  measurable_statistic := (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp
    (Measurable.of_eval fun _ ↦ by fun_prop)
  domain := domain
  isOpen_domain := isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change 0 < x 0 at hx
    change 0 < y 0 at hy
    change 0 < a * x 0 + b * y 0
    rcases eq_or_lt_of_le ha with rfl | ha
    · have : b = 1 := by linarith
      simpa [this] using hy
    · positivity
  partition p := -(1 / 2) * Real.log (p 0)
  normalized := normalized_carrier mu

theorem information_eq (mu : ℝ) {p : V} (hp : p ∈ domain) :
    (model mu).information p = Matrix.diagonal (fun _ ↦ (2 * (p 0)^2)⁻¹) := by
  have hp0 : 0 < p 0 := hp
  have hpos : (Matrix.diagonal (fun _ : Fin 1 ↦ (2 * (p 0)^2)⁻¹)).PosDef :=
    Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  apply (model mu).information_eq_of_variance hp hpos.isHermitian
  intro h
  rw [← ((model mu).directional_partition_moments (p := p) hp h).2.2]
  change iteratedDeriv 2 (fun t : ℝ ↦ -(1 / 2) * Real.log (p 0 + t * h 0)) 0 = _
  have hd (t : ℝ) (ht : p 0 + t * h 0 ≠ 0) :
      HasDerivAt (fun s : ℝ ↦ -(1 / 2) * Real.log (p 0 + s * h 0))
        (-(1 / 2) * (h 0 / (p 0 + t * h 0))) t := by
    simpa only [id_eq, one_mul] using
      ((((hasDerivAt_id t).mul_const (h 0)).const_add (p 0)).log ht).const_mul
        (-(1 / 2) : ℝ)
  have hc : ∀ᶠ t : ℝ in 𝓝 0, p 0 + t * h 0 ≠ 0 :=
    (show ContinuousAt (fun t : ℝ ↦ p 0 + t * h 0) 0 by fun_prop).eventually_ne
      (by simpa using hp0.ne')
  have he : deriv (fun t : ℝ ↦ -(1 / 2) * Real.log (p 0 + t * h 0)) =ᶠ[𝓝 0]
      fun t ↦ -(1 / 2) * (h 0 / (p 0 + t * h 0)) :=
    hc.mono fun t ht ↦ (hd t ht).deriv
  have hs := ((hasDerivAt_const (0 : ℝ) (h 0)).div
    (((hasDerivAt_id (0 : ℝ)).mul_const (h 0)).const_add (p 0))
    (by simpa using hp0.ne')).const_mul (-(1 / 2) : ℝ)
  simp only [Pi.div_def, id_eq, one_mul] at hs
  rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq, hs.deriv,
    real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [Matrix.mulVec, dotProduct, div_eq_mul_inv, mul_inv_rev]
  ring

noncomputable def toNatural (r : V) : V := embed ((r 0)^2)⁻¹

noncomputable def toScale (p : V) : V := embed (Real.sqrt (p 0))⁻¹

private theorem natural_mem {r : V} (hr : r ∈ domain) : toNatural r ∈ domain := by
  have h : 0 < r 0 := hr
  change 0 < ((r 0)^2)⁻¹
  positivity

private theorem inverse {r : V} (hr : r ∈ domain) : toScale (toNatural r) = r := by
  ext i
  have hi : i = 0 := Subsingleton.elim _ _
  subst i
  change (Real.sqrt (((r 0)^2)⁻¹))⁻¹ = r 0
  rw [Real.sqrt_inv, Real.sqrt_sq hr.le, inv_inv]

private theorem scale_pos {p : V} (hp : p ∈ domain) : 0 < toScale p 0 :=
  inv_pos.mpr (Real.sqrt_pos_of_pos hp)

private theorem scale_sq {p : V} (hp : p ∈ domain) :
    (toScale p 0)^2 = (p 0)⁻¹ := by
  change ((Real.sqrt (p 0))⁻¹)^2 = _
  rw [inv_pow, Real.sq_sqrt hp.le]

noncomputable def slope (p : V) : ℝ := -(toScale p 0) / (2 * p 0)

private theorem hasFDerivAt_toScale {p : V} (hp : p ∈ domain) :
    HasFDerivAt toScale (op (Matrix.diagonal (fun _ ↦ slope p))) p := by
  let project := EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)
  let lift : ℝ →L[ℝ] V := (1 : ℝ →L[ℝ] ℝ).smulRight (embed 1)
  have he (x : ℝ) : lift x = embed x := by
    ext i
    change x * (1 : ℝ) = x
    ring
  have hd := (Real.hasDerivAt_sqrt (show p 0 ≠ 0 from hp.ne')).inv
    (Real.sqrt_ne_zero'.mpr hp)
  have hd' : HasDerivAt (fun x : ℝ ↦ (Real.sqrt x)⁻¹) (slope p) (p 0) := by
    convert hd using 1
    change -(Real.sqrt (p 0))⁻¹ / (2 * p 0) = _
    rw [Real.sq_sqrt hp.le]
    field_simp [Real.sqrt_ne_zero'.mpr hp, (show 0 < p 0 from hp).ne']
  have hc := lift.hasFDerivAt.comp p (hd'.comp_hasFDerivAt p project.hasFDerivAt)
  convert hc using 1
  · funext x
    exact (he _).symm
  · ext x : 1
    ext i
    have hi : i = 0 := Subsingleton.elim _ _
    subst i
    simp [lift, project, Matrix.ofLp_toEuclideanCLM, Matrix.mulVec, dotProduct,
      embed_apply, mul_comm]

private theorem slope_ne {p : V} (hp : p ∈ domain) : slope p ≠ 0 :=
  div_ne_zero (neg_ne_zero.mpr (scale_pos hp).ne') (mul_ne_zero (by norm_num) hp.ne')

/-- Transport of the sufficient-statistic covariance to the scale coordinate. -/
theorem target_information_eq (mu : ℝ) {p : V} (hp : p ∈ domain) :
    Reparam.targetInformation (Matrix.diagonal (fun _ ↦ slope p)) ((model mu).information p) =
      Matrix.diagonal (fun _ ↦ 2 / (toScale p 0)^2) := by
  let a := slope p
  have hinv : (Matrix.diagonal (fun _ : Fin 1 ↦ a))⁻¹ =
      Matrix.diagonal (fun _ ↦ a⁻¹) := by
    apply Matrix.inv_eq_left_inv
    rw [Matrix.diagonal_mul_diagonal]
    simp [a, ← Matrix.diagonal_one, slope_ne hp]
  rw [Reparam.targetInformation, information_eq mu hp]
  change (Matrix.diagonal (fun _ ↦ a))⁻¹ᵀ * _ * (Matrix.diagonal (fun _ ↦ a))⁻¹ = _
  rw [hinv, Matrix.diagonal_transpose, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal]
  congr 1
  funext i
  simp [a, slope, div_eq_mul_inv]
  have hp0 : p 0 ≠ 0 := hp.ne'
  have hs0 := (scale_pos hp).ne'
  field_simp

noncomputable def law (mu : ℝ) (r : V) : Measure ℝ := (model mu).law (toNatural r)

@[expose] noncomputable def logDensity (mu x : ℝ) (r : V) : ℝ :=
  Real.log (2 / Real.pi) / 2 - Real.log (r 0) - (x - mu)^2 / (2 * (r 0)^2)

/-- Scale sigma is free and the support endpoint mu is held. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (mu : ℝ) {r : V} (hr : r ∈ domain) (sample : IIDSample P (law mu r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample (logDensity mu) domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 2 / (r 0)^2)) := by
  let p := toNatural r
  have hp : p ∈ domain := natural_mem hr
  let A : Matrix (Fin 1) (Fin 1) ℝ := Matrix.diagonal (fun _ ↦ slope p)
  have hA : IsUnit A := by
    apply (Matrix.isUnit_iff_isUnit_det _).mpr
    simp [A, slope_ne hp]
  have hmin : (model mu).MinimalAt p := by
    change ((model mu).information p).PosDef
    rw [information_eq mu hp]
    have hp0 : 0 < p 0 := hp
    exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample (logDensity mu) n ω ∘ toScale)
      (fun q ↦ sampleLogLikelihood sample (model mu).logDensity n ω q + c) (model mu).domain := by
    apply ae_of_all
    intro ω
    refine ⟨∑ _i ∈ Finset.range n, Real.log (2 / Real.pi) / 2, ?_⟩
    intro q hq
    change (∑ i ∈ Finset.range n, logDensity mu (sample.obs i ω) (toScale q)) =
      (∑ i ∈ Finset.range n, (model mu).logDensity (sample.obs i ω) q) + _
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    let x := sample.obs i ω
    change logDensity mu x (toScale q) =
      (⟪statistic mu x, q⟫ - -(1 / 2) * Real.log (q 0)) + Real.log (2 / Real.pi) / 2
    rw [statistic_inner, logDensity, scale_sq hq]
    have he := congrArg Real.log (scale_sq hq)
    rw [Real.log_pow, Real.log_inv] at he
    push_cast at he
    simp [div_eq_mul_inv]
    linarith
  have hmeas {f : V → ℝ} (hf : Measurable f) : Measurable (fun x ↦ embed (f x)) :=
    (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hf)
  have hproj := (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable
  have h := (model mu).mle_limit_reparam hp hmin sample
    (fun _ hq ↦ scale_pos hq) (fun _ hq ↦ natural_mem hq) (fun _ hq ↦ inverse hq)
    (hmeas (Real.continuous_sqrt.measurable.comp hproj).inv) (hmeas (hproj.pow_const 2).inv)
    hA (hasFDerivAt_toScale hp) hl m hmax
  dsimp only [A] at h
  rwa [target_information_eq mu hp, inverse hr] at h

end Asymptotics.ExpFamily.Hnorm

end
