module

public import Asymptotics.ExpFamily.Coordinates
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

public section

open InnerProductSpace Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.ExpFamily.Model

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω] {d e : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "W" => EuclideanSpace ℝ (Fin e)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable (F : Model X d) (b : EuclideanSpace ℝ (Fin d)) (A : EuclideanSpace ℝ (Fin e) →L[ℝ] EuclideanSpace ℝ (Fin d))

/-- Natural parameters in an affine chart. The base measure absorbs the offset. -/
noncomputable def affineSlice (F : Model X d) (b : V) (A : W →L[ℝ] V) : Model X e where
  base := F.base.withDensity (fun x ↦ ENNReal.ofReal (Real.exp ⟪F.statistic x, b⟫))
  statistic := A.adjoint ∘ F.statistic
  measurable_statistic := A.adjoint.continuous.measurable.comp F.measurable_statistic
  domain := {q | b + A q ∈ F.domain}
  isOpen_domain := F.isOpen_domain.preimage (continuous_const.add A.continuous)
  convex_domain := by
    intro x hx y hy s t hs ht hst
    change b + A (s • x + t • y) ∈ F.domain
    change b + A x ∈ F.domain at hx
    change b + A y ∈ F.domain at hy
    have h := F.convex_domain hx hy hs ht hst
    convert h using 1
    simp only [map_add, map_smul]
    have hb : b = s • b + t • b := by rw [← add_smul, hst, one_smul]
    conv_lhs => rw [hb]
    simp only [smul_add]
    abel
  partition := fun q ↦ F.partition (b + A q)
  normalized q hq := by
    have hm : Measurable (fun x ↦ ENNReal.ofReal (Real.exp ⟪F.statistic x, b⟫)) :=
      (((show Continuous (fun v : V ↦ ⟪v, b⟫) by fun_prop).measurable.comp F.measurable_statistic).exp).ennreal_ofReal
    have hn : Measurable (fun x ↦ ENNReal.ofReal
        (Real.exp (⟪A.adjoint (F.statistic x), q⟫ - F.partition (b + A q)))) :=
      (((show Continuous (fun v : V ↦ ⟪A.adjoint v, q⟫) by fun_prop).measurable.comp F.measurable_statistic).sub_const _).exp.ennreal_ofReal
    change (∫⁻ x, ENNReal.ofReal (Real.exp (⟪A.adjoint (F.statistic x), q⟫ - F.partition (b + A q))) ∂(F.base.withDensity (fun x ↦ ENNReal.ofReal (Real.exp ⟪F.statistic x, b⟫)))) = 1
    rw [lintegral_withDensity_eq_lintegral_mul _ hm hn]
    convert F.normalized (b + A q) hq using 1
    congr 1
    funext x
    simp only [Pi.mul_apply, ← ENNReal.ofReal_mul (Real.exp_pos _).le,
      ← Real.exp_add, A.adjoint_inner_left, inner_add_right, add_sub_assoc]

theorem affineSlice_law (q : W) :
    (F.affineSlice b A).law q = F.law (b + A q) := by
  unfold law affineSlice
  dsimp [logDensity]
  rw [← withDensity_mul]
  · congr 1
    funext x
    simp only [Pi.mul_apply, ← ENNReal.ofReal_mul (Real.exp_pos _).le,
      ← Real.exp_add, A.adjoint_inner_left, inner_add_right, add_sub_assoc]
  · exact (((show Continuous (fun v : V ↦ ⟪v, b⟫) by fun_prop).measurable.comp F.measurable_statistic).exp).ennreal_ofReal
  · exact (((show Continuous (fun v : V ↦ ⟪A.adjoint v, q⟫) by fun_prop).measurable.comp F.measurable_statistic).sub_const _).exp.ennreal_ofReal

/-- The slice information is the pullback quadratic form of full information. -/
theorem affineSlice_information {q : W} (hq : b + A q ∈ F.domain) (h : W) :
    ⟪op ((F.affineSlice b A).information q) h, h⟫ =
      ⟪op (F.information (b + A q)) (A h), A h⟫ := by
  rw [(F.affineSlice b A).information_form hq, F.information_form hq,
    F.affineSlice_law b A]
  congr 1
  funext x
  exact A.adjoint_inner_left h (F.statistic x)

theorem affineSlice_minimal {q : W} (hq : b + A q ∈ F.domain)
    (hm : F.MinimalAt (b + A q)) (hi : Function.Injective A) :
    (F.affineSlice b A).MinimalAt q := by
  apply Matrix.posDef_iff_dotProduct_mulVec.mpr
  constructor
  · change ((F.affineSlice b A).information q).IsHermitian
    rw [Matrix.isHermitian_iff_isSelfAdjoint]
    unfold IsSelfAdjoint information
    apply (Matrix.toEuclideanCLM (n := Fin e) (𝕜 := ℝ)).injective
    change op (star ((F.affineSlice b A).information q)) = op ((F.affineSlice b A).information q)
    rw [map_star]
    unfold information
    rw [StarAlgEquiv.apply_symm_apply]
    rw [ContinuousLinearMap.star_eq_adjoint]
    apply ContinuousLinearMap.ext
    intro x
    apply ext_inner_right ℝ
    intro y
    simp only [ContinuousLinearMap.adjoint_inner_left, continuousLinearMapOfBilin_apply]
    rw [real_inner_comm]
    simp only [continuousLinearMapOfBilin_apply]
    exact covarianceBilin_comm _ _
  · intro x hx
    let h : W := WithLp.toLp 2 x
    have hne : A h ≠ 0 := by
      intro hz
      apply hx
      simpa [h] using congrArg (WithLp.ofLp) (hi (hz.trans A.map_zero.symm))
    have hp := hm.dotProduct_mulVec_pos (show WithLp.ofLp (A h) ≠ 0 from
      fun hz ↦ hne (WithLp.ofLp_injective 2 (by simpa using hz)))
    rw [← Matrix.inner_toEuclideanCLM, real_inner_comm]
    change 0 < ⟪op ((F.affineSlice b A).information q) h, h⟫
    rw [
      F.affineSlice_information b A hq, real_inner_comm, Matrix.inner_toEuclideanCLM]
    simpa using hp

theorem affineSlice_mle_limit {q : W} (hq : b + A q ∈ F.domain)
    (hm : F.MinimalAt (b + A q)) (hi : Function.Injective A)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((F.affineSlice b A).law q))
    (m : EstimatorSequence Ω W)
    (hmax : MaximizesInProbability sample (F.affineSlice b A).logDensity
      (F.affineSlice b A).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q ((F.affineSlice b A).information q) :=
  (F.affineSlice b A).mle_limit hq (F.affineSlice_minimal b A hq hm hi) sample m hmax

/-- The original log density differs from the sliced one only by the carrier. -/
theorem affineSlice_logDensity (x : X) (q : W) :
    F.logDensity x (b + A q) =
      (F.affineSlice b A).logDensity x q + ⟪F.statistic x, b⟫ := by
  simp only [logDensity, affineSlice, Function.comp_apply, A.adjoint_inner_left, inner_add_right]
  ring

/-- Maximizing the original likelihood on the affine chart gives the same limit. -/
theorem affineSlice_mle_limit_original {q : W} (hq : b + A q ∈ F.domain)
    (hm : F.MinimalAt (b + A q)) (hi : Function.Injective A)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((F.affineSlice b A).law q))
    (m : EstimatorSequence Ω W)
    (hmax : MaximizesInProbability sample (fun x u ↦ F.logDensity x (b + A u))
      (F.affineSlice b A).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q ((F.affineSlice b A).information q) := by
  apply F.affineSlice_mle_limit b A hq hm hi sample m
  exact (maximizesInProbability_iff_add sample
    (fun x u _ ↦ F.affineSlice_logDensity b A x u) m).mp hmax

/-- Reported-coordinate version of the affine slice theorem. The
differentiable chart and its inverse must match the restricted likelihood,
not the unrestricted maximizer. -/
theorem affineSlice_mle_limit_reparam {q : W} (hq : b + A q ∈ F.domain)
    (hm : F.MinimalAt (b + A q)) (hi : Function.Injective A)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((F.affineSlice b A).law q))
    {D : Set W} {φ ψ : W → W}
    (hφ : MapsTo φ (F.affineSlice b A).domain D)
    (hψ : MapsTo ψ D (F.affineSlice b A).domain)
    (hinv : ∀ y ∈ D, φ (ψ y) = y) (hmφ : Measurable φ) (hmψ : Measurable ψ)
    {J : Matrix (Fin e) (Fin e) ℝ} (hJ : IsUnit J)
    (hd : HasFDerivAt φ (op J) q) {L : X → W → ℝ} {c : X → ℝ}
    (hL : ∀ x u, u ∈ (F.affineSlice b A).domain →
      L x (φ u) = F.logDensity x (b + A u) + c x)
    (m : EstimatorSequence Ω W) (hmax : MaximizesInProbability sample L D m) :
    Consistent P m.estimate (φ q) ∧ Efficient P m.estimate (φ q)
      (Reparam.targetInformation J ((F.affineSlice b A).information q)) := by
  apply (F.affineSlice b A).mle_limit_reparam hq (F.affineSlice_minimal b A hq hm hi)
    sample hφ hψ hinv hmφ hmψ hJ hd _ m hmax
  intro n
  apply ae_of_all
  intro ω
  refine ⟨∑ i ∈ Finset.range n, (⟪F.statistic (sample.obs i ω), b⟫ +
      c (sample.obs i ω)), ?_⟩
  intro u hu
  change (∑ i ∈ Finset.range n, L (sample.obs i ω) (φ u)) =
    (∑ i ∈ Finset.range n, (F.affineSlice b A).logDensity (sample.obs i ω) u) + _
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [hL _ _ hu, F.affineSlice_logDensity]
  ring

/-- Like the pointwise carrier version, but the density comparison only
needs to hold on the observations almost surely. Useful for positive support. -/
theorem affineSlice_mle_limit_reparam_ae {q : W} (hq : b + A q ∈ F.domain)
    (hm : F.MinimalAt (b + A q)) (hi : Function.Injective A)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((F.affineSlice b A).law q))
    {D : Set W} {φ ψ : W → W}
    (hφ : MapsTo φ (F.affineSlice b A).domain D)
    (hψ : MapsTo ψ D (F.affineSlice b A).domain)
    (hinv : ∀ y ∈ D, φ (ψ y) = y) (hmφ : Measurable φ) (hmψ : Measurable ψ)
    {J : Matrix (Fin e) (Fin e) ℝ} (hJ : IsUnit J)
    (hd : HasFDerivAt φ (op J) q) {L : X → W → ℝ} {c : X → ℝ}
    (hL : ∀ᵐ ω ∂P, ∀ i u, u ∈ (F.affineSlice b A).domain →
      L (sample.obs i ω) (φ u) = F.logDensity (sample.obs i ω) (b + A u) +
        c (sample.obs i ω))
    (m : EstimatorSequence Ω W) (hmax : MaximizesInProbability sample L D m) :
    Consistent P m.estimate (φ q) ∧ Efficient P m.estimate (φ q)
      (Reparam.targetInformation J ((F.affineSlice b A).information q)) := by
  apply (F.affineSlice b A).mle_limit_reparam hq (F.affineSlice_minimal b A hq hm hi)
    sample hφ hψ hinv hmφ hmψ hJ hd _ m hmax
  intro n
  filter_upwards [hL] with ω hω
  refine ⟨∑ i ∈ Finset.range n, (⟪F.statistic (sample.obs i ω), b⟫ +
      c (sample.obs i ω)), ?_⟩
  intro u hu
  change (∑ i ∈ Finset.range n, L (sample.obs i ω) (φ u)) =
    (∑ i ∈ Finset.range n, (F.affineSlice b A).logDensity (sample.obs i ω) u) + _
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [hω i u hu, F.affineSlice_logDensity]
  ring

end Asymptotics.ExpFamily.Model

namespace Asymptotics.ExpFamily.Held
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]

local notation "V₂" => EuclideanSpace ℝ (Fin 2)
local notation "V₁" => EuclideanSpace ℝ (Fin 1)

/-- A one-dimensional affine chart with a nonzero direction. -/
noncomputable def direction (v : V₂) : V₁ →L[ℝ] V₂ :=
  (EuclideanSpace.proj 0).smulRight v

theorem direction_injective {v : V₂} (hv : v ≠ 0) :
    Function.Injective (direction v) := by
  intro x y h
  apply sub_eq_zero.mp
  have he : direction v (x - y) = 0 := by rw [map_sub, h, sub_self]
  change (x - y) 0 • v = 0 at he
  have hz := (smul_eq_zero.mp he).resolve_right hv
  ext i
  have hi : i = 0 := Subsingleton.elim _ _
  subst i
  exact hz

/-- Fix the second coordinate of a two-dimensional natural parameter. -/
noncomputable def firstSlice (F : Model X 2) (c : ℝ) : Model X 1 :=
  F.affineSlice (!₂[0, c]) (direction (!₂[1, 0]))

/-- Fix the first coordinate of a two-dimensional natural parameter. -/
noncomputable def secondSlice (F : Model X 2) (c : ℝ) : Model X 1 :=
  F.affineSlice (!₂[c, 0]) (direction (!₂[0, 1]))

theorem firstSlice_chart (c : ℝ) (u : V₁) :
    (!₂[0, c] : V₂) + direction (!₂[1, 0]) u = !₂[u 0, c] := by
  ext i
  fin_cases i <;> simp [direction]

theorem secondSlice_chart (c : ℝ) (u : V₁) :
    (!₂[c, 0] : V₂) + direction (!₂[0, 1]) u = !₂[c, u 0] := by
  ext i
  fin_cases i <;> simp [direction]

/-- Lift a scalar coordinate change to the one-dimensional Euclidean chart. -/
noncomputable def scalarMap (f : ℝ → ℝ) (q : V₁) : V₁ := !₂[f (q 0)]

theorem scalarMap_measurable {f : ℝ → ℝ} (hf : Measurable f) :
    Measurable (scalarMap f) := by
  apply (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  exact hf.comp (EuclideanSpace.proj 0).continuous.measurable

theorem scalarMap_derivative {f : ℝ → ℝ} {q : V₁} {a : ℝ}
    (hf : HasDerivAt f a (q 0)) :
    HasFDerivAt (scalarMap f)
      (Matrix.toEuclideanCLM (𝕜 := ℝ) (Matrix.diagonal (fun _ : Fin 1 ↦ a))) q := by
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  let pr := EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)
  have hd := hf.comp_hasFDerivAt q (pr.hasFDerivAt (x := q))
  convert hd using 1
  · rfl
  · ext z : 1
    change (Matrix.toEuclideanCLM (𝕜 := ℝ) (Matrix.diagonal (fun _ : Fin 1 ↦ a)) z) 0 = _
    rw [show (Matrix.toEuclideanCLM (𝕜 := ℝ) (Matrix.diagonal (fun _ : Fin 1 ↦ a)) z) 0 =
    (Matrix.diagonal (fun _ : Fin 1 ↦ a) *ᵥ z.ofLp) 0 from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [pr, Matrix.mulVec, dotProduct]

theorem scalarJacobian_isUnit {a : ℝ} (ha : a ≠ 0) :
    IsUnit (Matrix.diagonal (fun _ : Fin 1 ↦ a)) := by
  rw [Matrix.isUnit_diagonal]
  exact Pi.isUnit_iff.mpr fun _ ↦ isUnit_iff_ne_zero.mpr ha

noncomputable def logistic (x : ℝ) : ℝ := Real.exp x / (1 + Real.exp x)

noncomputable def logOdds (p : ℝ) : ℝ := Real.log (p / (1 - p))

theorem logistic_mem (x : ℝ) : logistic x ∈ Ioo 0 1 := by
  have h : 0 < Real.exp x := Real.exp_pos _
  constructor
  · unfold logistic; positivity
  · unfold logistic; exact (div_lt_one (by positivity)).mpr (by linarith)

theorem logistic_logOdds {x : ℝ} (hx : x ∈ Ioo 0 1) : logistic (logOdds x) = x := by
  have h : 0 < x / (1 - x) := div_pos hx.1 (sub_pos.mpr hx.2)
  rw [logistic, logOdds, Real.exp_log h]
  have he := (sub_pos.mpr hx.2).ne'
  field_simp
  ring

theorem logOdds_logistic (x : ℝ) : logOdds (logistic x) = x := by
  have h : 0 < Real.exp x := Real.exp_pos _
  have he : logistic x / (1 - logistic x) = Real.exp x := by
    have h₁ : 1 - logistic x ≠ 0 := (sub_pos.mpr (logistic_mem x).2).ne'
    unfold logistic at *
    field_simp
    ring
  rw [logOdds, he, Real.log_exp]

theorem logistic_derivative (x : ℝ) :
    HasDerivAt logistic (Real.exp x / (1 + Real.exp x)^2) x := by
  have h := Real.hasDerivAt_exp x
  convert h.div (h.const_add 1) (by positivity) using 1
  · rfl
  · ring

noncomputable def normalSd (z : ℝ) : ℝ := Real.sqrt (1 / (2 * z))

noncomputable def normalPrecision (s : ℝ) : ℝ := 1 / (2 * s^2)

theorem normalSd_derivative {z : ℝ} (hz : 0 < z) :
    HasDerivAt normalSd (1 / (2 * Real.sqrt (1 / (2*z))) *
      (-((2*z)^2)⁻¹ * 2)) z := by
  have h : 0 < 2*z := by positivity
  have hh := (hasDerivAt_inv h.ne').comp z ((hasDerivAt_id z).const_mul 2)
  have hh' : HasDerivAt (fun x : ℝ ↦ 1 / (2*x)) (-((2*z)^2)⁻¹ * 2) z := by
    convert hh using 1
    · funext x
      rw [Function.comp_apply, one_div, mul_comm]
    · ring
  have hs := (Real.hasDerivAt_sqrt (show 0 < 1 / (2*z) by positivity).ne').comp z hh'
  exact hs

theorem invGaussMeanSlice_chart (mu : ℝ) (q : V₁) :
    (0 : V₂) + direction !₂[(mu⁻¹)^2, 1] q = !₂[q 0 / mu^2, q 0] := by
  ext i
  fin_cases i
  · simp [direction, div_eq_mul_inv, inv_pow]
  · simp [direction]

noncomputable def shapeToMean (shape z : ℝ) : ℝ := Real.sqrt (shape / z)

noncomputable def meanToShapeNatural (shape mu : ℝ) : ℝ := shape / mu^2

theorem shapeToMean_derivative {shape z : ℝ} (hs : 0 < shape) (hz : 0 < z) :
    HasDerivAt (shapeToMean shape) (1 / (2 * Real.sqrt (shape/z)) * (-shape / z^2)) z := by
  have h := (hasDerivAt_const z shape).div (hasDerivAt_id z) hz.ne'
  have hd : HasDerivAt (fun x : ℝ ↦ shape / x) (-shape / z^2) z := by
    simpa [id, Pi.div_def] using h
  exact (Real.hasDerivAt_sqrt (div_pos hs hz).ne').comp z hd

theorem nakaScaleSlice_chart (scale : ℝ) (q : V₁) :
    (0 : V₂) + direction !₂[1, scale⁻¹] q = !₂[q 0, q 0 / scale] := by
  ext i
  fin_cases i <;> simp [direction, div_eq_mul_inv]

noncomputable def scaledReciprocal (shape x : ℝ) : ℝ := shape / x

theorem scaledReciprocal_derivative (shape : ℝ) {x : ℝ} (hx : x ≠ 0) :
    HasDerivAt (scaledReciprocal shape) (-shape / x^2) x := by
  have h := (hasDerivAt_const x shape).div (hasDerivAt_id x) hx
  change HasDerivAt (fun y : ℝ ↦ shape / y) (-shape / x^2) x
  simpa [id, Pi.div_def] using h

end Asymptotics.ExpFamily.Held

end
