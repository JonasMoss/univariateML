module

public import Asymptotics.ExpFamily.Coordinates
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Analysis.Calculus.FDeriv.WithLp
public import Asymptotics.ExpFamily.Gamma
public import Asymptotics.ExpFamily.Beta
public import Asymptotics.ExpFamily.InvGauss
public import Asymptotics.ExpFamily.Normal
public import Asymptotics.ExpFamily.Lognormal
public import Asymptotics.ExpFamily.Families.Logitnorm
import all Asymptotics.ExpFamily.Lognormal
import all Asymptotics.ExpFamily.Families.Logitnorm
public import Asymptotics.ExpFamily.Families.Invgamma
public import Asymptotics.ExpFamily.Families.Naka
import all Asymptotics.ExpFamily.Families.Naka
public import Asymptotics.ExpFamily.Families.Lgamma
import all Asymptotics.ExpFamily.Families.Invgamma
import all Asymptotics.ExpFamily.Families.Lgamma
public import Asymptotics.ExpFamily.Families.Cmb
public import Asymptotics.ExpFamily.Families.Cmp
import all Asymptotics.Families.Gamma
import all Asymptotics.ExpFamily.Gamma
import all Asymptotics.ExpFamily.Beta
import all Asymptotics.ExpFamily.InvGauss
import all Asymptotics.Families.Beta
import all Asymptotics.ExpFamily.Normal
import all Asymptotics.ExpFamily.Families.Cmb
import all Asymptotics.ExpFamily.Families.Cmp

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

theorem gamma_minimal {p : V₂} (hp : 0 < p 0 ∧ 0 < p 1) :
    Gamma.model.MinimalAt p := by
  change (Gamma.model.information p).PosDef
  rw [Gamma.information_eq hp]
  exact Asymptotics.Gamma.information_posDef (show Asymptotics.Gamma.coords p ∈
    UnivariateML.Gamma.domain from hp)

theorem beta_minimal {p : V₂} (hp : 0 < p 0 ∧ 0 < p 1) :
    Beta.model.MinimalAt p := by
  change (Beta.model.information p).PosDef
  rw [Beta.information_eq hp]
  exact Asymptotics.Beta.information_posDef (show Asymptotics.Beta.coords p ∈
    UnivariateML.Beta.domain from hp)

theorem invGauss_minimal {p : V₂} (hp : p ∈ Asymptotics.InvGauss.positiveQuadrant) :
    InvGauss.model.MinimalAt p := by
  change (InvGauss.model.information p).PosDef
  rw [InvGauss.information_eq hp]
  exact Asymptotics.InvGauss.naturalInformation_posDef hp

theorem normal_centered_minimal (c v : ℝ) (hv : 0 < v) :
    (Normal.model c).MinimalAt (!₂[0, 1 / (2 * v)]) := by
  change ((Normal.model c).information (Normal.centered v)).PosDef
  rw [Normal.centered_information c v hv]
  exact Normal.natural_posDef hv

theorem cmb_minimal (size : ℕ) (hs : 2 ≤ size) (p : V₂) :
    (Cmb.model size).MinimalAt p := Cmb.minimal size hs p

theorem cmp_minimal {p : V₂} (hp : p ∈ Cmp.naturalDomain) :
    Cmp.model.MinimalAt p := Cmp.minimal hp

/-- Natural-coordinate limit along any nonconstant affine line in the family. -/
theorem gamma_line_mle_limit {b v : V₂} {q : V₁} (hv : v ≠ 0)
    (hp : 0 < (b + direction v q) 0 ∧ 0 < (b + direction v q) 1)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((Gamma.model.affineSlice b (direction v)).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Gamma.model.logDensity x (b + direction v u))
      (Gamma.model.affineSlice b (direction v)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((Gamma.model.affineSlice b (direction v)).information q) :=
  Gamma.model.affineSlice_mle_limit_original b (direction v) hp
    (gamma_minimal hp) (direction_injective hv) sample m hmax

/-- Natural-coordinate limit along any nonconstant affine line in the family. -/
theorem beta_line_mle_limit {b v : V₂} {q : V₁} (hv : v ≠ 0)
    (hp : 0 < (b + direction v q) 0 ∧ 0 < (b + direction v q) 1)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((Beta.model.affineSlice b (direction v)).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Beta.model.logDensity x (b + direction v u))
      (Beta.model.affineSlice b (direction v)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((Beta.model.affineSlice b (direction v)).information q) :=
  Beta.model.affineSlice_mle_limit_original b (direction v) hp
    (beta_minimal hp) (direction_injective hv) sample m hmax

/-- Natural-coordinate limit along any nonconstant affine line in the family. -/
theorem invGauss_line_mle_limit {b v : V₂} {q : V₁} (hv : v ≠ 0)
    (hp : b + direction v q ∈ Asymptotics.InvGauss.positiveQuadrant)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((InvGauss.model.affineSlice b (direction v)).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ InvGauss.model.logDensity x (b + direction v u))
      (InvGauss.model.affineSlice b (direction v)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((InvGauss.model.affineSlice b (direction v)).information q) :=
  InvGauss.model.affineSlice_mle_limit_original b (direction v) hp
    (invGauss_minimal hp) (direction_injective hv) sample m hmax

/-- Natural-coordinate limit along any nonconstant affine line in the family. -/
theorem cmp_line_mle_limit {b v : V₂} {q : V₁} (hv : v ≠ 0)
    (hp : b + direction v q ∈ Cmp.naturalDomain)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((Cmp.model.affineSlice b (direction v)).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Cmp.model.logDensity x (b + direction v u))
      (Cmp.model.affineSlice b (direction v)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((Cmp.model.affineSlice b (direction v)).information q) :=
  Cmp.model.affineSlice_mle_limit_original b (direction v) hp
    (cmp_minimal hp) (direction_injective hv) sample m hmax

/-- Natural-coordinate limit along any nonconstant affine line in the family. -/
theorem cmb_line_mle_limit (size : ℕ) (hs : 2 ≤ size) {b v : V₂} {q : V₁} (hv : v ≠ 0)
    (hp : b + direction v q ∈ (Cmb.model size).domain)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((Cmb.model size).affineSlice b (direction v)).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ (Cmb.model size).logDensity x (b + direction v u))
      ((Cmb.model size).affineSlice b (direction v)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      (((Cmb.model size).affineSlice b (direction v)).information q) :=
  (Cmb.model size).affineSlice_mle_limit_original b (direction v) hp
    (cmb_minimal size hs _) (direction_injective hv) sample m hmax

/-- Centering at the true mean makes both held-normal charts coordinate
lines. The truth can be any positive variance. -/
theorem normal_line_mle_limit (c variance : ℝ) (hvar : 0 < variance)
    {b v : V₂} {q : V₁} (hv : v ≠ 0)
    (hp : b + direction v q = !₂[0, 1 / (2 * variance)])
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((Normal.model c).affineSlice b (direction v)).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ (Normal.model c).logDensity x (b + direction v u))
      ((Normal.model c).affineSlice b (direction v)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      (((Normal.model c).affineSlice b (direction v)).information q) := by
  apply (Normal.model c).affineSlice_mle_limit_original b (direction v) _ _
    (direction_injective hv) sample m hmax
  · rw [hp]
    change 0 < 1 / (2 * variance)
    positivity
  · rw [hp]
    exact normal_centered_minimal c variance hvar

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

/-- The free coordinate is the original gamma first parameter. -/
theorem gamma_first_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((firstSlice Gamma.model c).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[u 0, c])
      (firstSlice Gamma.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((firstSlice Gamma.model c).information q) := by
  apply gamma_line_mle_limit (b := !₂[0, c]) (v := !₂[1, 0]) (q := q) (sample := sample) (m := m)
  · intro he
    have hz := congrArg (fun w : V₂ ↦ w 0) he
    norm_num at hz
  · rw [firstSlice_chart]
    exact ⟨hq, hc⟩
  · apply (maximizesInProbability_iff_add sample
      (c := Gamma.carrierLog) (fun x u _ ↦ ?_) m).mp hmax
    rw [firstSlice_chart]
    exact Gamma.logDensity_eq x _

/-- The free coordinate is the original gamma second parameter. -/
theorem gamma_second_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice Gamma.model c).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[c, u 0])
      (secondSlice Gamma.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((secondSlice Gamma.model c).information q) := by
  apply gamma_line_mle_limit (b := !₂[c, 0]) (v := !₂[0, 1]) (q := q) (sample := sample) (m := m)
  · intro he
    have hz := congrArg (fun w : V₂ ↦ w 1) he
    norm_num at hz
  · rw [secondSlice_chart]
    exact ⟨hc, hq⟩
  · apply (maximizesInProbability_iff_add sample
      (c := Gamma.carrierLog) (fun x u _ ↦ ?_) m).mp hmax
    rw [secondSlice_chart]
    exact Gamma.logDensity_eq x _

/-- The free coordinate is the original beta first parameter. -/
theorem beta_first_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((firstSlice Beta.model c).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.Beta.logDensity x !₂[u 0, c])
      (firstSlice Beta.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((firstSlice Beta.model c).information q) := by
  apply beta_line_mle_limit (b := !₂[0, c]) (v := !₂[1, 0]) (q := q) (sample := sample) (m := m)
  · intro he
    have hz := congrArg (fun w : V₂ ↦ w 0) he
    norm_num at hz
  · rw [firstSlice_chart]
    exact ⟨hq, hc⟩
  · apply (maximizesInProbability_iff_add sample
      (c := Beta.carrierLog) (fun x u _ ↦ ?_) m).mp hmax
    rw [firstSlice_chart]
    exact Beta.logDensity_eq x _

/-- The free coordinate is the original beta second parameter. -/
theorem beta_second_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice Beta.model c).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.Beta.logDensity x !₂[c, u 0])
      (secondSlice Beta.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((secondSlice Beta.model c).information q) := by
  apply beta_line_mle_limit (b := !₂[c, 0]) (v := !₂[0, 1]) (q := q) (sample := sample) (m := m)
  · intro he
    have hz := congrArg (fun w : V₂ ↦ w 1) he
    norm_num at hz
  · rw [secondSlice_chart]
    exact ⟨hc, hq⟩
  · apply (maximizesInProbability_iff_add sample
      (c := Beta.carrierLog) (fun x u _ ↦ ?_) m).mp hmax
    rw [secondSlice_chart]
    exact Beta.logDensity_eq x _

/-- CMP with lambda held, estimating the original dispersion. -/
theorem cmp_heldLambda_mle_limit (lambda : ℝ) (_hl : 0 < lambda) {q : V₁}
    (hq : 0 < q 0) {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice Cmp.model (Real.log lambda)).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample (fun k u ↦ Cmp.logDensity k !₂[lambda, u 0])
      (secondSlice Cmp.model (Real.log lambda)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((secondSlice Cmp.model (Real.log lambda)).information q) := by
  apply cmp_line_mle_limit (b := !₂[Real.log lambda, 0]) (v := !₂[0, 1])
    (q := q) (sample := sample) (m := m)
  · intro he
    have hz := congrArg (fun w : V₂ ↦ w 1) he
    norm_num at hz
  · rw [secondSlice_chart]
    exact hq
  · have he : (fun k (u : V₁) ↦ Cmp.model.logDensity k (!₂[Real.log lambda, 0] + direction !₂[0, 1] u)) =
        (fun k u ↦ Cmp.logDensity k !₂[lambda, u 0]) := by
      ext k u
      rw [secondSlice_chart]
      change ⟪Cmp.statistic k, !₂[Real.log lambda, u 0]⟫ -
        Real.log (Cmp.normalizer (Real.log lambda) (u 0)) = _
      rw [Cmp.statistic_inner]
      rfl
    rw [he]
    exact hmax

/-- CMB at fixed size and probability, estimating dispersion. -/
theorem cmb_heldProbSize_mle_limit (size : ℕ) (hs : 2 ≤ size) (prob : ℝ)
    (_hp : prob ∈ Ioo 0 1) {q : V₁} {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice (Cmb.model size) (Real.log (prob / (1 - prob)))).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample (fun k u ↦ Cmb.logDensity k !₂[prob, u 0])
      (secondSlice (Cmb.model size) (Real.log (prob / (1 - prob)))).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((secondSlice (Cmb.model size) (Real.log (prob / (1 - prob)))).information q) := by
  apply cmb_line_mle_limit size hs (b := !₂[Real.log (prob / (1 - prob)), 0])
    (v := !₂[0, 1]) (q := q) (sample := sample) (m := m)
  · intro he
    have hz := congrArg (fun w : V₂ ↦ w 1) he
    norm_num at hz
  · exact mem_univ _
  · have he : (fun k (u : V₁) ↦ (Cmb.model size).logDensity k
        (!₂[Real.log (prob / (1 - prob)), 0] + direction !₂[0, 1] u)) =
        (fun k u ↦ Cmb.logDensity k !₂[prob, u 0]) := by
      ext k u
      rw [secondSlice_chart]
      change ⟪Cmb.statistic k, !₂[Real.log (prob / (1 - prob)), u 0]⟫ -
        Real.log (Cmb.normalizer size (Real.log (prob / (1 - prob))) (u 0)) = _
      rw [Cmb.statistic_inner]
      rfl
    rw [he]
    exact hmax

/-- Transport a held gamma likelihood by the model's fixed observation bijection. -/
theorem invgamma_first_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((firstSlice Gamma.model c).law q).map Invgamma.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun y u ↦ Invgamma.logDensity y !₂[u 0, c])
      (firstSlice Gamma.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((firstSlice Gamma.model c).information q) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Invgamma.observationEquiv.symm
    (K := fun x u ↦ Asymptotics.Gamma.logDensity x !₂[u 0, c])
    (c := fun x ↦ -2 * Real.log x)
    (fun y u _ ↦ by
      have he : Invgamma.observationEquiv.symm y = y⁻¹ := by
        rfl
        
      simp [Invgamma.logDensity, he, Real.log_inv]) m).mpr hmax
  have hν : (((firstSlice Gamma.model c).law q).map Invgamma.observationEquiv).map
      Invgamma.observationEquiv.symm = (firstSlice Gamma.model c).law q := by
    rw [Measure.map_map Invgamma.observationEquiv.symm.measurable Invgamma.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (firstSlice Gamma.model c).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[u 0, c])
        (firstSlice Gamma.model c).domain m) :
      Consistent P m.estimate q ∧ Efficient P m.estimate q
        ((firstSlice Gamma.model c).information q) := by
    subst ν
    exact gamma_first_mle_limit c hc hq s m hm
  exact hlimit hν _ hK

/-- Transport a held gamma likelihood by the model's fixed observation bijection. -/
theorem invgamma_second_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((secondSlice Gamma.model c).law q).map Invgamma.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun y u ↦ Invgamma.logDensity y !₂[c, u 0])
      (secondSlice Gamma.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((secondSlice Gamma.model c).information q) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Invgamma.observationEquiv.symm
    (K := fun x u ↦ Asymptotics.Gamma.logDensity x !₂[c, u 0])
    (c := fun x ↦ -2 * Real.log x)
    (fun y u _ ↦ by
      have he : Invgamma.observationEquiv.symm y = y⁻¹ := by
        rfl
        
      simp [Invgamma.logDensity, he, Real.log_inv]) m).mpr hmax
  have hν : (((secondSlice Gamma.model c).law q).map Invgamma.observationEquiv).map
      Invgamma.observationEquiv.symm = (secondSlice Gamma.model c).law q := by
    rw [Measure.map_map Invgamma.observationEquiv.symm.measurable Invgamma.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (secondSlice Gamma.model c).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[c, u 0])
        (secondSlice Gamma.model c).domain m) :
      Consistent P m.estimate q ∧ Efficient P m.estimate q
        ((secondSlice Gamma.model c).information q) := by
    subst ν
    exact gamma_second_mle_limit c hc hq s m hm
  exact hlimit hν _ hK

/-- Transport a held gamma likelihood by the model's fixed observation bijection. -/
theorem lgamma_first_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((firstSlice Gamma.model c).law q).map Lgamma.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun y u ↦ Lgamma.logDensity y !₂[u 0, c])
      (firstSlice Gamma.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((firstSlice Gamma.model c).information q) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Lgamma.observationEquiv.symm
    (K := fun x u ↦ Asymptotics.Gamma.logDensity x !₂[u 0, c])
    (c := fun x ↦ x)
    (fun y u _ ↦ by
      have he : Lgamma.observationEquiv.symm y = Real.log (y : ℝ) := by
        have hx (x : ℝ) : (Lgamma.observationEquiv x : ℝ) = Real.exp x := rfl
        rw [← Real.log_exp (Lgamma.observationEquiv.symm y), ← hx, MeasurableEquiv.apply_symm_apply]
      simp [Lgamma.logDensity, he]) m).mpr hmax
  have hν : (((firstSlice Gamma.model c).law q).map Lgamma.observationEquiv).map
      Lgamma.observationEquiv.symm = (firstSlice Gamma.model c).law q := by
    rw [Measure.map_map Lgamma.observationEquiv.symm.measurable Lgamma.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (firstSlice Gamma.model c).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[u 0, c])
        (firstSlice Gamma.model c).domain m) :
      Consistent P m.estimate q ∧ Efficient P m.estimate q
        ((firstSlice Gamma.model c).information q) := by
    subst ν
    exact gamma_first_mle_limit c hc hq s m hm
  exact hlimit hν _ hK

/-- Transport a held gamma likelihood by the model's fixed observation bijection. -/
theorem lgamma_second_mle_limit (c : ℝ) {q : V₁} (hc : 0 < c) (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((secondSlice Gamma.model c).law q).map Lgamma.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun y u ↦ Lgamma.logDensity y !₂[c, u 0])
      (secondSlice Gamma.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((secondSlice Gamma.model c).information q) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Lgamma.observationEquiv.symm
    (K := fun x u ↦ Asymptotics.Gamma.logDensity x !₂[c, u 0])
    (c := fun x ↦ x)
    (fun y u _ ↦ by
      have he : Lgamma.observationEquiv.symm y = Real.log (y : ℝ) := by
        have hx (x : ℝ) : (Lgamma.observationEquiv x : ℝ) = Real.exp x := rfl
        rw [← Real.log_exp (Lgamma.observationEquiv.symm y), ← hx, MeasurableEquiv.apply_symm_apply]
      simp [Lgamma.logDensity, he]) m).mpr hmax
  have hν : (((secondSlice Gamma.model c).law q).map Lgamma.observationEquiv).map
      Lgamma.observationEquiv.symm = (secondSlice Gamma.model c).law q := by
    rw [Measure.map_map Lgamma.observationEquiv.symm.measurable Lgamma.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (secondSlice Gamma.model c).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[c, u 0])
        (secondSlice Gamma.model c).domain m) :
      Consistent P m.estimate q ∧ Efficient P m.estimate q
        ((secondSlice Gamma.model c).information q) := by
    subst ν
    exact gamma_second_mle_limit c hc hq s m hm
  exact hlimit hν _ hK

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

/-- Shape held, with the public Gamma scale (reciprocal rate) estimated. -/
theorem gamma_heldShape_scale_mle_limit (shape : ℝ) (hs : 0 < shape) {q : V₁}
    (hq : 0 < q 0) {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice Gamma.model shape).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[shape, (u 0)⁻¹])
      {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap Inv.inv q) ∧ Efficient P m.estimate (scalarMap Inv.inv q)
      (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ -((q 0)^2)⁻¹))
        ((secondSlice Gamma.model shape).information q)) := by
  have hp : (!₂[shape, 0] : V₂) + direction !₂[0, 1] q ∈ Gamma.model.domain := by
    rw [secondSlice_chart]
    exact ⟨hs, hq⟩
  apply Gamma.model.affineSlice_mle_limit_reparam !₂[shape, 0] (direction !₂[0, 1])
    hp (gamma_minimal hp) _ sample (φ := scalarMap Inv.inv) (ψ := scalarMap Inv.inv)
    _ _ _ (scalarMap_measurable measurable_inv) (scalarMap_measurable measurable_inv)
    (scalarJacobian_isUnit (neg_ne_zero.mpr (inv_ne_zero (pow_ne_zero 2 hq.ne'))))
    (scalarMap_derivative (hasDerivAt_inv hq.ne')) (c := Gamma.carrierLog) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : V₂ ↦ v 1) he
    norm_num at hz
  · intro u hu
    change (!₂[shape, 0] : V₂) + direction !₂[0, 1] u ∈ Gamma.model.domain at hu
    rw [secondSlice_chart] at hu
    exact inv_pos.mpr hu.2
  · intro u hu
    change (!₂[shape, 0] : V₂) + direction !₂[0, 1] (scalarMap Inv.inv u) ∈ Gamma.model.domain
    rw [secondSlice_chart]
    exact ⟨hs, inv_pos.mpr hu⟩
  · intro u _
    ext i
    fin_cases i
    simp [scalarMap]
  · intro x u _
    rw [secondSlice_chart]
    change Asymptotics.Gamma.logDensity x !₂[shape, ((u 0)⁻¹)⁻¹] = _
    rw [inv_inv]
    exact Gamma.logDensity_eq x _

/-- CMP with dispersion held, estimating lambda rather than log lambda. -/
theorem cmp_heldNu_mle_limit (nu : ℝ) (hn : 0 < nu) {q : V₁}
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((firstSlice Cmp.model nu).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Cmp.logDensity x !₂[u 0, nu]) {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap Real.exp q) ∧ Efficient P m.estimate (scalarMap Real.exp q)
      (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ Real.exp (q 0)))
        ((firstSlice Cmp.model nu).information q)) := by
  have hp : (!₂[0, nu] : V₂) + direction !₂[1, 0] q ∈ Cmp.model.domain := by
    rw [firstSlice_chart]
    exact hn
  apply Cmp.model.affineSlice_mle_limit_reparam !₂[0, nu] (direction !₂[1, 0])
    hp (cmp_minimal hp) _ sample (φ := scalarMap Real.exp) (ψ := scalarMap Real.log)
    _ _ _ (scalarMap_measurable Real.measurable_exp) (scalarMap_measurable Real.measurable_log)
    (scalarJacobian_isUnit (Real.exp_pos _).ne')
    (scalarMap_derivative (Real.hasDerivAt_exp _)) (c := fun _ ↦ 0) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : V₂ ↦ v 0) he
    norm_num at hz
  · intro u _
    exact Real.exp_pos _
  · intro u _
    change (!₂[0, nu] : V₂) + direction !₂[1, 0] (scalarMap Real.log u) ∈ Cmp.model.domain
    rw [firstSlice_chart]
    exact hn
  · intro u hu
    ext i
    fin_cases i
    exact Real.exp_log hu
  · intro x u _
    rw [firstSlice_chart, add_zero]
    change Real.log (Real.exp (u 0)) * Cmp.count x + nu * Cmp.negLogFactorial x -
      Real.log (Cmp.normalizer (Real.log (Real.exp (u 0))) nu) =
      ⟪Cmp.statistic x, !₂[u 0, nu]⟫ - Real.log (Cmp.normalizer (u 0) nu)
    rw [Real.log_exp, Cmp.statistic_inner]
    rfl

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

/-- CMB with size and dispersion fixed; the reported coordinate is probability. -/
theorem cmb_heldNuSize_mle_limit (size : ℕ) (hs : 2 ≤ size) (nu : ℝ) {q : V₁}
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((firstSlice (Cmb.model size) nu).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Cmb.logDensity x !₂[u 0, nu]) {u | u 0 ∈ Ioo 0 1} m) :
    Consistent P m.estimate (scalarMap logistic q) ∧ Efficient P m.estimate (scalarMap logistic q)
      (Reparam.targetInformation
        (Matrix.diagonal (fun _ : Fin 1 ↦ Real.exp (q 0) / (1 + Real.exp (q 0))^2))
        ((firstSlice (Cmb.model size) nu).information q)) := by
  have hp : (!₂[0, nu] : V₂) + direction !₂[1, 0] q ∈ (Cmb.model size).domain := mem_univ _
  have hm₁ : Measurable logistic := by unfold logistic; fun_prop
  have hm₂ : Measurable logOdds := by unfold logOdds; fun_prop
  apply (Cmb.model size).affineSlice_mle_limit_reparam !₂[0, nu] (direction !₂[1, 0])
    hp (cmb_minimal size hs _) _ sample (φ := scalarMap logistic) (ψ := scalarMap logOdds)
    _ _ _ (scalarMap_measurable hm₁) (scalarMap_measurable hm₂)
    (scalarJacobian_isUnit (by positivity : Real.exp (q 0) / (1 + Real.exp (q 0))^2 ≠ 0))
    (scalarMap_derivative (logistic_derivative _)) (c := fun _ ↦ 0) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : V₂ ↦ v 0) he
    norm_num at hz
  · intro u _
    exact logistic_mem _
  · intro u _
    exact mem_univ _
  · intro u hu
    ext i
    fin_cases i
    exact logistic_logOdds hu
  · intro x u _
    rw [firstSlice_chart, add_zero]
    change logOdds (logistic (u 0)) * Cmb.count x + nu * Cmb.logChoose x -
      Real.log (Cmb.normalizer size (logOdds (logistic (u 0))) nu) =
      ⟪Cmb.statistic x, !₂[u 0, nu]⟫ - Real.log (Cmb.normalizer size (u 0) nu)
    rw [logOdds_logistic, Cmb.statistic_inner]
    rfl

/-- Fix standard deviation, estimate mean. Center the natural family at
the true mean, so the source truth is the origin on the affine line. -/
theorem normal_heldSd_mle_limit (c sd : ℝ) (hs : 0 < sd)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Normal.logDensity x !₂[u 0, sd^2]) univ m) :
    Consistent P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0) ∧
      Efficient P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0)
        (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ sd^2))
          ((firstSlice (Normal.model c) (1 / (2 * sd^2))).information 0)) := by
  let b : V₂ := !₂[0, 1 / (2 * sd^2)]
  let v : V₂ := !₂[1, 0]
  have hp : b + direction v 0 ∈ (Normal.model c).domain := by
    change 0 < (b + direction v 0) 1
    rw [map_zero, add_zero]
    change 0 < 1 / (2 * sd^2)
    positivity
  have hm : (Normal.model c).MinimalAt (b + direction v 0) := by
    rw [map_zero, add_zero]
    exact normal_centered_minimal c (sd^2) (by positivity)
  have hd : HasDerivAt (fun z : ℝ ↦ c + sd^2 * z) (sd^2) ((0 : V₁) 0) := by
    simpa using ((hasDerivAt_id ((0 : V₁) 0)).const_mul (sd^2)).const_add c
  apply (Normal.model c).affineSlice_mle_limit_reparam b (direction v) hp hm _ sample
    (φ := scalarMap (fun z ↦ c + sd^2 * z)) (ψ := scalarMap (fun z ↦ (z-c)/sd^2))
    _ _ _ (scalarMap_measurable (by fun_prop)) (scalarMap_measurable (by fun_prop))
    (scalarJacobian_isUnit (pow_ne_zero 2 hs.ne')) (scalarMap_derivative hd)
    (c := fun _ ↦ 0) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : V₂ ↦ v 0) he
    norm_num [v] at hz
  · intro u _
    exact mem_univ _
  · intro u _
    change b + direction v (scalarMap (fun z ↦ (z-c)/sd^2) u) ∈ (Normal.model c).domain
    dsimp [b, v]
    rw [firstSlice_chart]
    change 0 < 1 / (2 * sd^2)
    positivity
  · intro u _
    ext i
    fin_cases i
    change c + sd^2 * ((u 0 - c) / sd^2) = u 0
    field_simp
    ring
  · intro x u hu
    rw [add_zero]
    have he : Normal.toReported c (b + direction v u) =
        !₂[c + sd^2 * u 0, sd^2] := by
      dsimp [b, v]
      rw [firstSlice_chart]
      ext i
      fin_cases i
      · change c + u 0 / (2 * (1 / (2 * sd^2))) = c + sd^2 * u 0
        field_simp
      · change 1 / (2 * (1 / (2 * sd^2))) = sd^2
        field_simp
    change Normal.logDensity x !₂[c + sd^2 * u 0, sd^2] =
      (Normal.model c).logDensity x (b + direction v u)
    rw [← he]
    exact (Normal.density_eq c x hu).symm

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

/-- Fix mean, estimate standard deviation. -/
theorem normal_heldMean_mle_limit (c : ℝ) {q : V₁} (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice (Normal.model c) 0).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Normal.logDensity x !₂[c, (u 0)^2]) {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap normalSd q) ∧
      Efficient P m.estimate (scalarMap normalSd q)
        (Reparam.targetInformation
          (Matrix.diagonal (fun _ : Fin 1 ↦ 1 / (2 * Real.sqrt (1 / (2*q 0))) *
            (-((2*q 0)^2)⁻¹ * 2)))
          ((secondSlice (Normal.model c) 0).information q)) := by
  let b : V₂ := !₂[0, 0]
  let v : V₂ := !₂[0, 1]
  have hp : b + direction v q ∈ (Normal.model c).domain := by
    dsimp [b, v]
    rw [secondSlice_chart]
    exact hq
  have hm : (Normal.model c).MinimalAt (b + direction v q) := by
    dsimp [b, v]
    rw [secondSlice_chart]
    have h := normal_centered_minimal c (1 / (2*q 0)) (by positivity)
    have he : (1 : ℝ) / (2 * (1 / (2*q 0))) = q 0 := by field_simp
    simpa only [he] using h
  have hnon : (1 / (2 * Real.sqrt (1 / (2*q 0))) *
      (-((2*q 0)^2)⁻¹ * 2)) ≠ 0 := by
    apply mul_ne_zero
    · positivity
    · apply mul_ne_zero
      · exact neg_ne_zero.mpr (inv_ne_zero (pow_ne_zero 2 (by positivity)))
      · norm_num
  have hm₁ : Measurable normalSd := by unfold normalSd; fun_prop
  have hm₂ : Measurable normalPrecision := by unfold normalPrecision; fun_prop
  apply (Normal.model c).affineSlice_mle_limit_reparam b (direction v) hp hm _ sample
    (φ := scalarMap normalSd) (ψ := scalarMap normalPrecision)
    _ _ _ (scalarMap_measurable hm₁) (scalarMap_measurable hm₂)
    (scalarJacobian_isUnit hnon) (scalarMap_derivative (normalSd_derivative hq))
    (c := fun _ ↦ 0) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : V₂ ↦ v 1) he
    norm_num [v] at hz
  · intro u hu
    change b + direction v u ∈ (Normal.model c).domain at hu
    dsimp [b, v] at hu
    rw [secondSlice_chart] at hu
    have h : 0 < u 0 := hu
    change 0 < normalSd (u 0)
    unfold normalSd
    positivity
  · intro u hu
    change b + direction v (scalarMap normalPrecision u) ∈ (Normal.model c).domain
    dsimp [b, v]
    rw [secondSlice_chart]
    change 0 < normalPrecision (u 0)
    have h : 0 < u 0 := hu
    unfold normalPrecision
    positivity
  · intro u hu
    ext i
    fin_cases i
    change normalSd (normalPrecision (u 0)) = u 0
    unfold normalSd normalPrecision
    have h : 0 < u 0 := hu
    rw [show 1 / (2 * (1 / (2 * (u 0)^2))) = (u 0)^2 by field_simp,
      Real.sqrt_sq h.le]
  · intro x u hu
    rw [add_zero]
    have h : 0 < u 0 := by
      change b + direction v u ∈ (Normal.model c).domain at hu
      dsimp [b, v] at hu
      rw [secondSlice_chart] at hu
      exact hu
    have he : Normal.toReported c (b + direction v u) = !₂[c, (normalSd (u 0))^2] := by
      dsimp [b, v]
      rw [secondSlice_chart]
      ext i
      fin_cases i
      · change c + 0 / (2 * u 0) = c
        simp
      · change 1 / (2 * u 0) = (Real.sqrt (1 / (2 * u 0)))^2
        rw [Real.sq_sqrt (by positivity)]
    change Normal.logDensity x !₂[c, (normalSd (u 0))^2] =
      (Normal.model c).logDensity x (b + direction v u)
    rw [← he]
    exact (Normal.density_eq c x hu).symm

/-- Normal held-sd limit after a fixed observation transformation. -/
theorem lognormal_heldSd_mle_limit (c sd : ℝ) (hs : 0 < sd)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0).map Lognormal.expEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample (fun y u ↦ Lognormal.logDensity (y : ℝ) !₂[u 0, sd^2])
      univ m) :
    Consistent P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0) ∧ Efficient P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0)
      (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ sd^2))
          ((firstSlice (Normal.model c) (1 / (2 * sd^2))).information 0)) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Lognormal.expEquiv.symm
    (K := fun x u ↦ Normal.logDensity x !₂[u 0, sd^2])
    (c := fun x ↦ x)
    (fun y u _ ↦ by
      have he : Real.log (y : ℝ) = Lognormal.expEquiv.symm y := by
        have hx (x : ℝ) : (Lognormal.expEquiv x : ℝ) = Real.exp x := rfl
        rw [← Real.log_exp (Lognormal.expEquiv.symm y), ← hx, MeasurableEquiv.apply_symm_apply]
      simp [Lognormal.logDensity, he]) m).mpr hmax
  have hν : (((firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0).map Lognormal.expEquiv).map
      Lognormal.expEquiv.symm = (firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0 := by
    rw [Measure.map_map Lognormal.expEquiv.symm.measurable Lognormal.expEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Normal.logDensity x !₂[u 0, sd^2]) univ m) :
      Consistent P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0) ∧ Efficient P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0)
        (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ sd^2))
          ((firstSlice (Normal.model c) (1 / (2 * sd^2))).information 0)) := by
    subst ν
    exact normal_heldSd_mle_limit c sd hs s m hm
  exact hlimit hν _ hK

/-- Normal held-mean limit after a fixed observation transformation. -/
theorem lognormal_heldMean_mle_limit (c : ℝ) {q : V₁} (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((secondSlice (Normal.model c) 0).law q).map Lognormal.expEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample (fun y u ↦ Lognormal.logDensity (y : ℝ) !₂[c, (u 0)^2])
      {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap normalSd q) ∧ Efficient P m.estimate (scalarMap normalSd q)
      (Reparam.targetInformation
          (Matrix.diagonal (fun _ : Fin 1 ↦ 1 / (2 * Real.sqrt (1 / (2*q 0))) *
            (-((2*q 0)^2)⁻¹ * 2)))
          ((secondSlice (Normal.model c) 0).information q)) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Lognormal.expEquiv.symm
    (K := fun x u ↦ Normal.logDensity x !₂[c, (u 0)^2])
    (c := fun x ↦ x)
    (fun y u _ ↦ by
      have he : Real.log (y : ℝ) = Lognormal.expEquiv.symm y := by
        have hx (x : ℝ) : (Lognormal.expEquiv x : ℝ) = Real.exp x := rfl
        rw [← Real.log_exp (Lognormal.expEquiv.symm y), ← hx, MeasurableEquiv.apply_symm_apply]
      simp [Lognormal.logDensity, he]) m).mpr hmax
  have hν : (((secondSlice (Normal.model c) 0).law q).map Lognormal.expEquiv).map
      Lognormal.expEquiv.symm = (secondSlice (Normal.model c) 0).law q := by
    rw [Measure.map_map Lognormal.expEquiv.symm.measurable Lognormal.expEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (secondSlice (Normal.model c) 0).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Normal.logDensity x !₂[c, (u 0)^2]) {u | 0 < u 0} m) :
      Consistent P m.estimate (scalarMap normalSd q) ∧ Efficient P m.estimate (scalarMap normalSd q)
        (Reparam.targetInformation
          (Matrix.diagonal (fun _ : Fin 1 ↦ 1 / (2 * Real.sqrt (1 / (2*q 0))) *
            (-((2*q 0)^2)⁻¹ * 2)))
          ((secondSlice (Normal.model c) 0).information q)) := by
    subst ν
    exact normal_heldMean_mle_limit c hq s m hm
  exact hlimit hν _ hK

/-- Normal held-sd limit after a fixed observation transformation. -/
theorem logitnorm_heldSd_mle_limit (c sd : ℝ) (hs : 0 < sd)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0).map Logitnorm.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample (fun y u ↦ Logitnorm.logDensity y !₂[u 0, sd])
      univ m) :
    Consistent P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0) ∧ Efficient P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0)
      (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ sd^2))
          ((firstSlice (Normal.model c) (1 / (2 * sd^2))).information 0)) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Logitnorm.observationEquiv.symm
    (K := fun x u ↦ Normal.logDensity x !₂[u 0, sd^2])
    (c := fun x ↦ Real.log (Logitnorm.observationEquiv x : ℝ) + Real.log (1 - (Logitnorm.observationEquiv x : ℝ)))
    (fun y u _ ↦ by
      rw [Logitnorm.observationEquiv.apply_symm_apply, Logitnorm.logDensity]
      have hv : Logitnorm.toVariance (!₂[u 0, sd] : V₂) = !₂[u 0, sd^2] := by
        ext j
        fin_cases j
        · rfl
        · change sd * |sd| = sd^2
          rw [abs_of_pos hs, pow_two]
      rw [hv]
      change Normal.logDensity (Logitnorm.logit y) !₂[u 0, sd^2] = _
      ring) m).mpr hmax
  have hν : (((firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0).map Logitnorm.observationEquiv).map
      Logitnorm.observationEquiv.symm = (firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0 := by
    rw [Measure.map_map Logitnorm.observationEquiv.symm.measurable Logitnorm.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (firstSlice (Normal.model c) (1 / (2 * sd^2))).law 0)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Normal.logDensity x !₂[u 0, sd^2]) univ m) :
      Consistent P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0) ∧ Efficient P m.estimate (scalarMap (fun z ↦ c + sd^2 * z) 0)
        (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ sd^2))
          ((firstSlice (Normal.model c) (1 / (2 * sd^2))).information 0)) := by
    subst ν
    exact normal_heldSd_mle_limit c sd hs s m hm
  exact hlimit hν _ hK

/-- Normal held-mean limit after a fixed observation transformation. -/
theorem logitnorm_heldMean_mle_limit (c : ℝ) {q : V₁} (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((secondSlice (Normal.model c) 0).law q).map Logitnorm.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample (fun y u ↦ Logitnorm.logDensity y !₂[c, u 0])
      {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap normalSd q) ∧ Efficient P m.estimate (scalarMap normalSd q)
      (Reparam.targetInformation
          (Matrix.diagonal (fun _ : Fin 1 ↦ 1 / (2 * Real.sqrt (1 / (2*q 0))) *
            (-((2*q 0)^2)⁻¹ * 2)))
          ((secondSlice (Normal.model c) 0).information q)) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Logitnorm.observationEquiv.symm
    (K := fun x u ↦ Normal.logDensity x !₂[c, (u 0)^2])
    (c := fun x ↦ Real.log (Logitnorm.observationEquiv x : ℝ) + Real.log (1 - (Logitnorm.observationEquiv x : ℝ)))
    (fun y u hu ↦ by
      rw [Logitnorm.observationEquiv.apply_symm_apply, Logitnorm.logDensity]
      have hv : Logitnorm.toVariance (!₂[c, u 0] : V₂) = !₂[c, (u 0)^2] := by
        ext j
        fin_cases j
        · rfl
        · change u 0 * |u 0| = (u 0)^2
          rw [abs_of_pos (show 0 < u 0 from hu), pow_two]
      rw [hv]
      change Normal.logDensity (Logitnorm.logit y) !₂[c, (u 0)^2] = _
      ring) m).mpr hmax
  have hν : (((secondSlice (Normal.model c) 0).law q).map Logitnorm.observationEquiv).map
      Logitnorm.observationEquiv.symm = (secondSlice (Normal.model c) 0).law q := by
    rw [Measure.map_map Logitnorm.observationEquiv.symm.measurable Logitnorm.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (secondSlice (Normal.model c) 0).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Normal.logDensity x !₂[c, (u 0)^2]) {u | 0 < u 0} m) :
      Consistent P m.estimate (scalarMap normalSd q) ∧ Efficient P m.estimate (scalarMap normalSd q)
        (Reparam.targetInformation
          (Matrix.diagonal (fun _ : Fin 1 ↦ 1 / (2 * Real.sqrt (1 / (2*q 0))) *
            (-((2*q 0)^2)⁻¹ * 2)))
          ((secondSlice (Normal.model c) 0).information q)) := by
    subst ν
    exact normal_heldMean_mle_limit c hq s m hm
  exact hlimit hν _ hK

theorem invGauss_sample_positive {b v : V₂} {q : V₁}
    {P : Measure Ω} (sample : IIDSample P ((InvGauss.model.affineSlice b (direction v)).law q)) :
    ∀ᵐ ω ∂P, ∀ i : ℕ, 0 < sample.obs i ω := by
  apply ae_all_iff.mpr
  intro i
  apply ((sample.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
  rw [InvGauss.model.affineSlice_law, InvGauss.law_eq, Asymptotics.InvGauss.naturalMeasure]
  exact (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)

theorem invGauss_logDensity_eq {p : V₂} (hp : p ∈ Asymptotics.InvGauss.positiveQuadrant)
    {x : ℝ} (hx : 0 < x) :
    Asymptotics.InvGauss.logDensity x (Asymptotics.InvGauss.toMeanShape p) =
      InvGauss.model.logDensity x p + (-(3/2) * Real.log x) := by
  rw [Asymptotics.InvGauss.logDensity_eq_natural
    (Asymptotics.InvGauss.toMeanShape_mapsTo hp) hx, Asymptotics.InvGauss.toNatural_toMeanShape hp]
  change Asymptotics.InvGauss.naturalLogDensity x p =
    ⟪InvGauss.statistic x, p⟫ - Asymptotics.InvGauss.logPartition p + (-(3/2) * Real.log x)
  rw [InvGauss.statistic_inner, Asymptotics.InvGauss.directionStatistic,
    Asymptotics.InvGauss.naturalLogDensity]
  ring

noncomputable def invGaussMeanSlice (mu : ℝ) : Model ℝ 1 :=
  InvGauss.model.affineSlice 0 (direction !₂[(mu⁻¹)^2, 1])

theorem invGaussMeanSlice_chart (mu : ℝ) (q : V₁) :
    (0 : V₂) + direction !₂[(mu⁻¹)^2, 1] q = !₂[q 0 / mu^2, q 0] := by
  ext i
  fin_cases i
  · simp [direction, div_eq_mul_inv, inv_pow]
  · simp [direction]

/-- Mean held, the line parameter is exactly the reported shape. -/
theorem invGauss_heldMean_mle_limit (mu : ℝ) (hmu : 0 < mu) {q : V₁} (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((invGaussMeanSlice mu).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.InvGauss.logDensity x !₂[mu, u 0]) {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap id q) ∧ Efficient P m.estimate (scalarMap id q)
      (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ 1))
        ((invGaussMeanSlice mu).information q)) := by
  let v : V₂ := !₂[(mu⁻¹)^2, 1]
  have hp : (0 : V₂) + direction v q ∈ InvGauss.model.domain := by
    dsimp [v]
    rw [invGaussMeanSlice_chart]
    exact ⟨by change 0 < q 0 / mu^2; positivity, hq⟩
  apply InvGauss.model.affineSlice_mle_limit_reparam_ae 0 (direction v) hp
    (invGauss_minimal hp) _ sample (φ := scalarMap id) (ψ := scalarMap id)
    _ _ _ (scalarMap_measurable measurable_id) (scalarMap_measurable measurable_id)
    (scalarJacobian_isUnit (by norm_num : (1 : ℝ) ≠ 0))
    (scalarMap_derivative (hasDerivAt_id _))
    (c := fun x ↦ -(3/2) * Real.log x) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun w : V₂ ↦ w 1) he
    norm_num [v] at hz
  · intro u hu
    change (0 : V₂) + direction v u ∈ InvGauss.model.domain at hu
    dsimp [v] at hu
    rw [invGaussMeanSlice_chart] at hu
    exact hu.2
  · intro u hu
    change (0 : V₂) + direction v (scalarMap id u) ∈ InvGauss.model.domain
    dsimp [v]
    rw [invGaussMeanSlice_chart]
    have h : 0 < u 0 := hu
    exact ⟨by change 0 < u 0 / mu^2; positivity, h⟩
  · intro u _
    ext i
    fin_cases i
    rfl
  · filter_upwards [invGauss_sample_positive sample] with ω hω
    intro i u hu
    have h : (0 : V₂) + direction v u ∈ InvGauss.model.domain := hu
    dsimp [v] at h ⊢
    rw [invGaussMeanSlice_chart] at h ⊢
    have he : Asymptotics.InvGauss.toMeanShape (!₂[u 0 / mu^2, u 0] : V₂) = !₂[mu, u 0] := by
      ext j
      fin_cases j
      · change Real.sqrt (u 0 / (u 0 / mu^2)) = mu
        have hu' : 0 < u 0 := h.2
        rw [show u 0 / (u 0 / mu^2) = mu^2 by field_simp, Real.sqrt_sq hmu.le]
      · rfl
    change Asymptotics.InvGauss.logDensity (sample.obs i ω) !₂[mu, u 0] = _
    rw [← he]
    exact invGauss_logDensity_eq h (hω i)

noncomputable def shapeToMean (shape z : ℝ) : ℝ := Real.sqrt (shape / z)

noncomputable def meanToShapeNatural (shape mu : ℝ) : ℝ := shape / mu^2

theorem shapeToMean_derivative {shape z : ℝ} (hs : 0 < shape) (hz : 0 < z) :
    HasDerivAt (shapeToMean shape) (1 / (2 * Real.sqrt (shape/z)) * (-shape / z^2)) z := by
  have h := (hasDerivAt_const z shape).div (hasDerivAt_id z) hz.ne'
  have hd : HasDerivAt (fun x : ℝ ↦ shape / x) (-shape / z^2) z := by
    simpa [id, Pi.div_def] using h
  exact (Real.hasDerivAt_sqrt (div_pos hs hz).ne').comp z hd

/-- Shape held, transfer the first natural coordinate to the reported mean. -/
theorem invGauss_heldShape_mle_limit (shape : ℝ) (hs : 0 < shape) {q : V₁} (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((firstSlice InvGauss.model shape).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.InvGauss.logDensity x !₂[u 0, shape]) {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap (shapeToMean shape) q) ∧
      Efficient P m.estimate (scalarMap (shapeToMean shape) q)
        (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦
          1 / (2 * Real.sqrt (shape/q 0)) * (-shape / (q 0)^2)))
          ((firstSlice InvGauss.model shape).information q)) := by
  have hp : (!₂[0, shape] : V₂) + direction !₂[1, 0] q ∈ InvGauss.model.domain := by
    rw [firstSlice_chart]
    exact ⟨hq, hs⟩
  have hd : 1 / (2 * Real.sqrt (shape/q 0)) * (-shape / (q 0)^2) ≠ 0 := by
    apply mul_ne_zero
    · positivity
    · exact div_ne_zero (neg_ne_zero.mpr hs.ne') (pow_ne_zero 2 hq.ne')
  apply InvGauss.model.affineSlice_mle_limit_reparam_ae !₂[0, shape] (direction !₂[1, 0]) hp
    (invGauss_minimal hp) _ sample (φ := scalarMap (shapeToMean shape))
    (ψ := scalarMap (meanToShapeNatural shape))
    _ _ _ (scalarMap_measurable (by unfold shapeToMean; fun_prop))
    (scalarMap_measurable (by unfold meanToShapeNatural; fun_prop))
    (scalarJacobian_isUnit hd) (scalarMap_derivative (shapeToMean_derivative hs hq))
    (c := fun x ↦ -(3/2) * Real.log x) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun w : V₂ ↦ w 0) he
    norm_num at hz
  · intro u hu
    change (!₂[0, shape] : V₂) + direction !₂[1, 0] u ∈ InvGauss.model.domain at hu
    rw [firstSlice_chart] at hu
    have h : 0 < u 0 := hu.1
    change 0 < Real.sqrt (shape / u 0)
    positivity
  · intro u hu
    change (!₂[0, shape] : V₂) + direction !₂[1, 0] (scalarMap (meanToShapeNatural shape) u) ∈
      InvGauss.model.domain
    rw [firstSlice_chart]
    have h : 0 < u 0 := hu
    exact ⟨by change 0 < shape / (u 0)^2; positivity, hs⟩
  · intro u hu
    ext j
    fin_cases j
    have h : 0 < u 0 := hu
    change Real.sqrt (shape / (shape / (u 0)^2)) = u 0
    rw [show shape / (shape / (u 0)^2) = (u 0)^2 by field_simp, Real.sqrt_sq h.le]
  · filter_upwards [invGauss_sample_positive sample] with ω hω
    intro i u hu
    have h : (!₂[0, shape] : V₂) + direction !₂[1, 0] u ∈ InvGauss.model.domain := hu
    rw [firstSlice_chart] at h ⊢
    change Asymptotics.InvGauss.logDensity (sample.obs i ω)
      (Asymptotics.InvGauss.toMeanShape !₂[u 0, shape]) = _
    exact invGauss_logDensity_eq h (hω i)

noncomputable def nakaScaleSlice (scale : ℝ) : Model ℝ 1 :=
  Gamma.model.affineSlice 0 (direction !₂[1, scale⁻¹])

theorem nakaScaleSlice_chart (scale : ℝ) (q : V₁) :
    (0 : V₂) + direction !₂[1, scale⁻¹] q = !₂[q 0, q 0 / scale] := by
  ext i
  fin_cases i <;> simp [direction, div_eq_mul_inv]

/-- Fixed mean-square scale, the Nakagami shape traces an affine ray in the
gamma shape-rate chart. -/
theorem naka_heldScale_mle_limit (scale : ℝ) (hs : 0 < scale) {q : V₁} (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((nakaScaleSlice scale).law q).map Naka.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Naka.logDensity x !₂[u 0, scale]) (nakaScaleSlice scale).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q ((nakaScaleSlice scale).information q) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Naka.observationEquiv.symm
    (K := fun x u ↦ Asymptotics.Gamma.logDensity x !₂[u 0, u 0 / scale])
    (c := fun x ↦ -(Real.log 2 + Real.log (Naka.observationEquiv x)))
    (fun y u _ ↦ by
      rw [Naka.observationEquiv.apply_symm_apply, Naka.logDensity]
      change Asymptotics.Gamma.logDensity (Naka.observationEquiv.symm y) !₂[u 0, u 0 / scale] =
        Asymptotics.Gamma.logDensity (Naka.observationEquiv.symm y) !₂[u 0, u 0 / scale] + _ + _
      ring) m).mpr hmax
  have hν : (((nakaScaleSlice scale).law q).map Naka.observationEquiv).map
      Naka.observationEquiv.symm = (nakaScaleSlice scale).law q := by
    rw [Measure.map_map Naka.observationEquiv.symm.measurable Naka.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (nakaScaleSlice scale).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[u 0, u 0 / scale])
        (nakaScaleSlice scale).domain m) :
      Consistent P m.estimate q ∧ Efficient P m.estimate q ((nakaScaleSlice scale).information q) := by
    subst ν
    apply gamma_line_mle_limit (b := 0) (v := !₂[1, scale⁻¹])
      (q := q) (sample := s) (m := m)
    · intro he
      have hz := congrArg (fun w : V₂ ↦ w 0) he
      norm_num at hz
    · rw [nakaScaleSlice_chart]
      exact ⟨hq, by change 0 < q 0 / scale; positivity⟩
    · apply (maximizesInProbability_iff_add s (c := Gamma.carrierLog) (fun x u _ ↦ ?_) m).mp hm
      rw [nakaScaleSlice_chart]
      exact Gamma.logDensity_eq x _
  exact hlimit hν _ hK

noncomputable def scaledReciprocal (shape x : ℝ) : ℝ := shape / x

theorem scaledReciprocal_derivative (shape : ℝ) {x : ℝ} (hx : x ≠ 0) :
    HasDerivAt (scaledReciprocal shape) (-shape / x^2) x := by
  have h := (hasDerivAt_const x shape).div (hasDerivAt_id x) hx
  change HasDerivAt (fun y : ℝ ↦ shape / y) (-shape / x^2) x
  simpa [id, Pi.div_def] using h

/-- Latent gamma limit for the Nakagami scale when shape is fixed. -/
theorem naka_heldShape_latent_mle_limit (shape : ℝ) (hs : 0 < shape) {q : V₁}
    (hq : 0 < q 0) {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice Gamma.model shape).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[shape, shape / u 0])
      {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap (scaledReciprocal shape) q) ∧
      Efficient P m.estimate (scalarMap (scaledReciprocal shape) q)
        (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ -shape / (q 0)^2))
          ((secondSlice Gamma.model shape).information q)) := by
  have hp : (!₂[shape, 0] : V₂) + direction !₂[0, 1] q ∈ Gamma.model.domain := by
    rw [secondSlice_chart]
    exact ⟨hs, hq⟩
  have he : ∀ x > 0, shape / (shape / x) = x := by
    intro x hx
    field_simp
  have hm : Measurable (scaledReciprocal shape) := by unfold scaledReciprocal; fun_prop
  apply Gamma.model.affineSlice_mle_limit_reparam !₂[shape, 0] (direction !₂[0, 1])
    hp (gamma_minimal hp) _ sample
    (φ := scalarMap (scaledReciprocal shape)) (ψ := scalarMap (scaledReciprocal shape))
    _ _ _ (scalarMap_measurable hm) (scalarMap_measurable hm)
    (scalarJacobian_isUnit (div_ne_zero (neg_ne_zero.mpr hs.ne') (pow_ne_zero 2 hq.ne')))
    (scalarMap_derivative (scaledReciprocal_derivative shape hq.ne')) (c := Gamma.carrierLog) _ m hmax
  · apply direction_injective
    intro hz
    have h := congrArg (fun v : V₂ ↦ v 1) hz
    norm_num at h
  · intro u hu
    change (!₂[shape, 0] : V₂) + direction !₂[0, 1] u ∈ Gamma.model.domain at hu
    rw [secondSlice_chart] at hu
    exact div_pos hs hu.2
  · intro u hu
    change (!₂[shape, 0] : V₂) + direction !₂[0, 1] (scalarMap (scaledReciprocal shape) u) ∈
      Gamma.model.domain
    rw [secondSlice_chart]
    exact ⟨hs, div_pos hs hu⟩
  · intro u hu
    ext i
    fin_cases i
    exact he _ hu
  · intro x u hu
    change (!₂[shape, 0] : V₂) + direction !₂[0, 1] u ∈ Gamma.model.domain at hu
    rw [secondSlice_chart] at hu ⊢
    change Asymptotics.Gamma.logDensity x !₂[shape, shape / (shape / u 0)] = _
    rw [he (u 0) (show 0 < u 0 from hu.2)]
    exact Gamma.logDensity_eq x _

/-- Fixed shape, estimate mean-square scale in the reported Nakagami coordinate. -/
theorem naka_heldShape_mle_limit (shape : ℝ) (hs : 0 < shape) {q : V₁}
    (hq : 0 < q 0) {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (((secondSlice Gamma.model shape).law q).map Naka.observationEquiv))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Naka.logDensity x !₂[shape, u 0]) {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap (scaledReciprocal shape) q) ∧
      Efficient P m.estimate (scalarMap (scaledReciprocal shape) q)
        (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ -shape / (q 0)^2))
          ((secondSlice Gamma.model shape).information q)) := by
  have hK := (sample.maximizesInProbability_mapObservations_iff Naka.observationEquiv.symm
    (K := fun x u ↦ Asymptotics.Gamma.logDensity x !₂[shape, shape / u 0])
    (c := fun x ↦ -(Real.log 2 + Real.log (Naka.observationEquiv x)))
    (fun y u _ ↦ by
      rw [Naka.observationEquiv.apply_symm_apply, Naka.logDensity]
      change Asymptotics.Gamma.logDensity (Naka.observationEquiv.symm y) !₂[shape, shape / u 0] =
        Asymptotics.Gamma.logDensity (Naka.observationEquiv.symm y) !₂[shape, shape / u 0] + _ + _
      ring) m).mpr hmax
  have hν : (((secondSlice Gamma.model shape).law q).map Naka.observationEquiv).map
      Naka.observationEquiv.symm = (secondSlice Gamma.model shape).law q := by
    rw [Measure.map_map Naka.observationEquiv.symm.measurable Naka.observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = (secondSlice Gamma.model shape).law q)
      (s : IIDSample P ν) (hm : MaximizesInProbability s
        (fun x u ↦ Asymptotics.Gamma.logDensity x !₂[shape, shape / u 0]) {u | 0 < u 0} m) :
      Consistent P m.estimate (scalarMap (scaledReciprocal shape) q) ∧
        Efficient P m.estimate (scalarMap (scaledReciprocal shape) q)
          (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ -shape / (q 0)^2))
            ((secondSlice Gamma.model shape).information q)) := by
    subst ν
    exact naka_heldShape_latent_mle_limit shape hs hq s m hm
  exact hlimit hν _ hK

end Asymptotics.ExpFamily.Held

end
