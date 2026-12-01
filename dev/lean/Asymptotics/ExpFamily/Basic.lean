module

public import Asymptotics.Convex.Gaussian
public import Mathlib.Probability.Moments.MGFAnalytic
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.Analysis.Convex.Continuous
import Mathlib.Analysis.Convex.Extrema
import Mathlib.Probability.StrongLaw

set_option linter.style.header false

/-! # Regular exponential families in natural coordinates -/

public section

open InnerProductSpace Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.ExpFamily

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω] {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- An open convex natural parameter domain with normalized exponential densities.
The partition is supplied explicitly so that instances can use a closed form. -/
structure Model (X : Type*) [MeasurableSpace X] (d : ℕ) where
  base : Measure X
  statistic : X → EuclideanSpace ℝ (Fin d)
  measurable_statistic : Measurable statistic
  domain : Set (EuclideanSpace ℝ (Fin d))
  isOpen_domain : IsOpen domain
  convex_domain : Convex ℝ domain
  partition : EuclideanSpace ℝ (Fin d) → ℝ
  normalized : ∀ p ∈ domain,
    (∫⁻ x, ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - partition p)) ∂base) = 1

/-- Dropping a parameter-independent log-density term preserves the
maximization event at every sample size. -/
theorem maximizesInProbability_iff_add {Θ : Type*} [MeasurableSpace Θ]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν) {D : Set Θ}
    {L K : X → Θ → ℝ} {c : X → ℝ}
    (he : ∀ x θ, θ ∈ D → K x θ = L x θ + c x)
    (m : EstimatorSequence Ω Θ) :
    MaximizesInProbability sample K D m ↔ MaximizesInProbability sample L D m := by
  have hL (n : ℕ) (ω : Ω) (θ : Θ) (hθ : θ ∈ D) :
      sampleLogLikelihood sample K n ω θ =
        sampleLogLikelihood sample L n ω θ + ∑ i ∈ Finset.range n, c (sample.obs i ω) := by
    simp only [sampleLogLikelihood, he _ _ hθ, Finset.sum_add_distrib]
  have hm (n : ℕ) (ω : Ω) : (m.estimate n ω ∈ D ∧
        IsMaxOn (sampleLogLikelihood sample K n ω) D (m.estimate n ω)) ↔
      (m.estimate n ω ∈ D ∧ IsMaxOn (sampleLogLikelihood sample L n ω) D (m.estimate n ω)) := by
    apply and_congr_right
    intro hθ
    simp only [isMaxOn_iff]
    apply forall_congr'
    intro y
    apply forall_congr'
    intro hy
    rw [hL n ω _ hy, hL n ω _ hθ, add_le_add_iff_right]
  unfold MaximizesInProbability
  simp only [hm]

namespace Model

variable (F : Model X d)

@[expose] noncomputable def logDensity (x : X) (p : V) : ℝ :=
  ⟪F.statistic x, p⟫ - F.partition p

@[expose] noncomputable def law (p : V) : Measure X :=
  F.base.withDensity fun x ↦ ENNReal.ofReal (Real.exp (F.logDensity x p))

theorem isProbabilityMeasure_law {p : V} (hp : p ∈ F.domain) :
    IsProbabilityMeasure (F.law p) := by
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ]
  exact F.normalized p hp

@[expose] def parameter (p : V) (hp : p ∈ F.domain) : InteriorPoint V :=
  ⟨F.domain, F.isOpen_domain, p, hp⟩

@[expose] noncomputable def projection (h : V) (x : X) : ℝ :=
  ⟪F.statistic x, h⟫

private theorem measurable_projection (h : V) : Measurable (F.projection h) :=
  (continuous_iff_continuousAt.mpr fun _ ↦ continuousAt_id.inner continuousAt_const).measurable.comp
    F.measurable_statistic

private theorem line_logDensity (p h : V) (t : ℝ) (x : X) :
    F.logDensity x (p + t • h) =
      F.logDensity x p + t * F.projection h x - (F.partition (p + t • h) - F.partition p) := by
  simp only [logDensity, projection, inner_add_right, real_inner_smul_right]
  ring

/-- Exponential tilting along a line changes the natural parameter. -/
theorem exponential_tilt {p h : V} {t : ℝ} (hz : p + t • h ∈ F.domain) :
    Integrable (fun x ↦ Real.exp (t * F.projection h x)) (F.law p) ∧
    mgf (F.projection h) (F.law p) t = Real.exp (F.partition (p + t • h) - F.partition p) := by
  let z := p + t • h
  let c := F.partition z - F.partition p
  let pdf (q : V) (x : X) := ENNReal.ofReal (Real.exp (F.logDensity x q))
  have hpdf (q : V) : Measurable (pdf q) :=
    (((F.measurable_projection q).sub_const _).exp).ennreal_ofReal
  have hm := ((F.measurable_projection h).const_mul t).exp
  have hlin : (∫⁻ x, ENNReal.ofReal (Real.exp (t * F.projection h x)) ∂F.law p) =
      ENNReal.ofReal (Real.exp c) := by
    rw [law, lintegral_withDensity_eq_lintegral_mul _ (hpdf p) hm.ennreal_ofReal]
    have he (x : X) : pdf p x * ENNReal.ofReal (Real.exp (t * F.projection h x)) =
        ENNReal.ofReal (Real.exp c) * pdf z x := by
      simp only [pdf, ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
      congr 2
      dsimp [c, z]
      linarith only [F.line_logDensity p h t x]
    simp_rw [Pi.mul_apply, he]
    have hmass : (∫⁻ x, pdf z x ∂F.base) = 1 := F.normalized z hz
    rw [lintegral_const_mul _ (hpdf z), hmass, mul_one]
  have hpos : 0 ≤ᵐ[F.law p] fun x ↦ Real.exp (t * F.projection h x) :=
    ae_of_all _ fun _ ↦ (Real.exp_pos _).le
  refine ⟨⟨hm.aestronglyMeasurable, ?_⟩, ?_⟩
  · rw [hasFiniteIntegral_iff_ofReal hpos, hlin]
    exact ENNReal.ofReal_lt_top
  · rw [mgf, integral_eq_lintegral_of_nonneg_ae hpos hm.aestronglyMeasurable, hlin,
      ENNReal.toReal_ofReal (Real.exp_pos _).le]

private theorem line_cgf {p : V} (hp : p ∈ F.domain) (h : V) :
    0 ∈ interior (integrableExpSet (F.projection h) (F.law p)) ∧
    (fun t : ℝ ↦ F.partition (p + t • h)) =ᶠ[𝓝 0]
      (fun t ↦ cgf (F.projection h) (F.law p) t + F.partition p) := by
  have hline : Continuous (fun t : ℝ ↦ p + t • h) := by fun_prop
  have hmem : ∀ᶠ t : ℝ in 𝓝 0, p + t • h ∈ F.domain :=
    (F.isOpen_domain.preimage hline).mem_nhds (by simpa using hp)
  refine ⟨mem_interior_iff_mem_nhds.mpr (hmem.mono fun _ ht ↦ (F.exponential_tilt ht).1), ?_⟩
  filter_upwards [hmem] with t ht
  rw [cgf, (F.exponential_tilt ht).2, Real.log_exp, sub_add_cancel]

/-- The first and second derivatives along a line are the mean and variance
of the corresponding projection of the sufficient statistic. -/
theorem directional_partition_moments {p : V} (hp : p ∈ F.domain) (h : V) :
    MemLp (F.projection h) 2 (F.law p) ∧
    deriv (fun t : ℝ ↦ F.partition (p + t • h)) 0 =
      (∫ x, F.projection h x ∂F.law p) ∧
    iteratedDeriv 2 (fun t : ℝ ↦ F.partition (p + t • h)) 0 =
      Var[F.projection h; F.law p] := by
  let _ := F.isProbabilityMeasure_law hp
  obtain ⟨hi, he⟩ := F.line_cgf hp h
  have h₂ := memLp_of_mem_interior_integrableExpSet hi 2
  refine ⟨h₂, ?_, ?_⟩
  · rw [he.deriv_eq, deriv_add_const, deriv_cgf_zero hi]
    simp [Measure.real]
  · rw [he.iteratedDeriv_eq 2, iteratedDeriv_succ']
    rw [show deriv (fun t ↦ cgf (F.projection h) (F.law p) t + F.partition p) =
      deriv (cgf (F.projection h) (F.law p)) from funext fun t ↦ deriv_add_const _]
    rw [← iteratedDeriv_succ', iteratedDeriv_two_cgf hi,
      deriv_cgf_zero hi, variance_eq_sub h₂]
    simp [mgf, Measure.real]

theorem partition_convex : ConvexOn ℝ F.domain F.partition := by
  refine ⟨F.convex_domain, ?_⟩
  intro p hp q hq a b ha hb hab
  let z := a • p + b • q
  have hz := F.convex_domain hp hq ha hb hab
  let c := F.partition z - (a * F.partition p + b * F.partition q)
  let pdf (u : V) (x : X) := ENNReal.ofReal (Real.exp (F.logDensity x u))
  have hm (u : V) : Measurable (pdf u) :=
    (((F.measurable_projection u).sub_const _).exp).ennreal_ofReal
  have hi (u : V) (hu : u ∈ F.domain) : ∫⁻ x, pdf u x ∂F.base = 1 := F.normalized u hu
  have hpt (x : X) : ENNReal.ofReal (Real.exp c) * pdf z x ≤
      ENNReal.ofReal a * pdf p x + ENNReal.ofReal b * pdf q x := by
    simp only [pdf, ← ENNReal.ofReal_mul ha, ← ENNReal.ofReal_mul hb,
      ← ENNReal.ofReal_mul (Real.exp_pos _).le,
      ← ENNReal.ofReal_add (mul_nonneg ha (Real.exp_pos _).le)
        (mul_nonneg hb (Real.exp_pos _).le)]
    apply ENNReal.ofReal_le_ofReal
    have he : c + F.logDensity x z = a * F.logDensity x p + b * F.logDensity x q := by
      simp only [c, z, logDensity, inner_add_right, real_inner_smul_right]
      ring
    rw [← Real.exp_add, he]
    exact convexOn_exp.2 (mem_univ _) (mem_univ _) ha hb hab
  have h := lintegral_mono (μ := F.base) hpt
  rw [lintegral_const_mul _ (hm z), hi z hz, mul_one,
    lintegral_add_left (f := fun x ↦ ENNReal.ofReal a * pdf p x) (measurable_const.mul (hm p)),
    lintegral_const_mul _ (hm p),
    lintegral_const_mul _ (hm q), hi p hp, hi q hq, mul_one, mul_one,
    ← ENNReal.ofReal_add ha hb, hab, ENNReal.ofReal_one] at h
  change F.partition z ≤ a * F.partition p + b * F.partition q
  have hc : c ≤ 0 := Real.exp_le_one_iff.mp
    ((ENNReal.ofReal_le_ofReal_iff zero_le_one).mp (by simpa using h))
  exact sub_nonpos.mp hc

theorem logDensity_concave (x : X) : ConcaveOn ℝ F.domain (F.logDensity x) := by
  refine ⟨F.convex_domain, ?_⟩
  intro p hp q hq a b ha hb hab
  have hh := F.partition_convex.2 hp hq ha hb hab
  change F.partition (a • p + b • q) ≤ a * F.partition p + b * F.partition q at hh
  simp only [logDensity, inner_add_right, real_inner_smul_right, smul_eq_mul]
  linarith

theorem partition_rootN_expansion {p : V} (hp : p ∈ F.domain) (h : V) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) *
      (F.partition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - F.partition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ x, F.projection h x ∂F.law p))
      atTop (𝓝 (Var[F.projection h; F.law p] / 2)) := by
  obtain ⟨hi, he⟩ := F.line_cgf hp h
  let f (t : ℝ) := cgf (F.projection h) (F.law p) t + F.partition p
  let s := interior (integrableExpSet (F.projection h) (F.law p))
  have hs : IsOpen s := isOpen_interior
  have hd (t : ℝ) (ht : t ∈ s) : ContDiffAt ℝ 2 f t :=
    ((analyticAt_cgf ht).add analyticAt_const).contDiffAt
  obtain ⟨_, hm, hv⟩ := F.directional_partition_moments hp h
  rw [he.deriv_eq] at hm
  rw [he.iteratedDeriv_eq 2] at hv
  have htaylor (t : ℝ) : taylorWithinEval f 2 s 0 t =
      f 0 + t * (∫ x, F.projection h x ∂F.law p) +
        t ^ 2 / 2 * Var[F.projection h; F.law p] := by
    rw [taylorWithinEval_succ f 1 s 0 t, taylorWithinEval_succ f 0 s 0 t, taylor_within_zero_eval]
    norm_num only [Nat.cast_zero, Nat.cast_one, Nat.factorial_zero, Nat.factorial_one, zero_add,
      mul_one, pow_one, inv_one, one_mul, sub_zero, smul_eq_mul, iteratedDerivWithin_one]
    rw [derivWithin_of_isOpen hs hi, hm,
      iteratedDerivWithin_eq_iteratedDeriv hs.uniqueDiffOn (hd 0 hi) hi, hv]
    ring
  have ht := taylor_tendsto (show Convex ℝ s from convex_integrableExpSet.interior) hi
    (show ContDiffOn ℝ 2 f s from fun t ht ↦ (hd t ht).contDiffWithinAt)
  simp_rw [htaylor] at ht
  have hroot : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hr := ht.comp (tendsto_nhdsWithin_iff.mpr ⟨hroot, hroot.eventually (hs.mem_nhds hi)⟩)
  have hr' := hr.add_const (Var[F.projection h; F.law p] / 2)
  simp only [zero_add] at hr'
  refine hr'.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ), hroot.eventually he] with n hn hn'
  have hsq : ((Real.sqrt (n : ℝ))⁻¹) ^ 2 = (n : ℝ)⁻¹ := by
    rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _)]
  have hf0 : f 0 = F.partition p := by simpa only [zero_smul, add_zero] using he.eq_of_nhds.symm
  change F.partition (p + (Real.sqrt (n : ℝ))⁻¹ • h) = f _ at hn'
  simp only [Function.comp_apply, sub_zero, smul_eq_mul, hsq, inv_inv, hf0, ← hn']
  field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne']
  ring

@[expose] noncomputable def score (p : V) (x : X) : V :=
  F.statistic x - ∫ y, F.statistic y ∂F.law p

@[expose] noncomputable def information (p : V) : Matrix (Fin d) (Fin d) ℝ :=
  (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)).symm
    (continuousLinearMapOfBilin (covarianceBilin ((F.law p).map F.statistic)))

theorem statistic_memLp {p : V} (hp : p ∈ F.domain) : MemLp F.statistic 2 (F.law p) := by
  apply MemLp.of_eval_piLp
  intro i
  convert (F.directional_partition_moments hp (EuclideanSpace.basisFun (Fin d) ℝ i)).1 using 1
  funext x
  change F.statistic x i = ⟪F.statistic x, EuclideanSpace.basisFun (Fin d) ℝ i⟫
  rw [real_inner_comm, EuclideanSpace.basisFun_inner]

private theorem integral_projection {p : V} (hp : p ∈ F.domain) (h : V) :
    (∫ x, F.projection h x ∂F.law p) = ⟪(∫ x, F.statistic x ∂F.law p), h⟫ := by
  let _ := F.isProbabilityMeasure_law hp
  have he : F.projection h = fun x ↦ ⟪h, F.statistic x⟫ :=
    funext fun _ ↦ real_inner_comm _ _
  rw [he, integral_inner ((F.statistic_memLp hp).integrable (by norm_num))]
  exact real_inner_comm _ _

theorem score_projection {p : V} (hp : p ∈ F.domain) (h : V) (x : X) :
    ⟪F.score p x, h⟫ = F.projection h x - ∫ y, F.projection h y ∂F.law p := by
  rw [F.integral_projection hp, score, inner_sub_left]
  rfl

/-- The information quadratic form is the variance of the projected statistic. -/
theorem information_form {p : V} (hp : p ∈ F.domain) (h : V) :
    ⟪op (F.information p) h, h⟫ = Var[F.projection h; F.law p] := by
  let _ := F.isProbabilityMeasure_law hp
  have hm : MemLp id 2 ((F.law p).map F.statistic) :=
    (memLp_map_measure_iff aestronglyMeasurable_id F.measurable_statistic.aemeasurable).2
      (F.statistic_memLp hp)
  rw [information, StarAlgEquiv.apply_symm_apply, continuousLinearMapOfBilin_apply,
    covarianceBilin_self hm, variance_map]
  · congr 1
    funext x
    exact real_inner_comm _ _
  · exact (innerSL ℝ h).continuous.measurable.aemeasurable
  · exact F.measurable_statistic.aemeasurable

/-- Directional gradient and Hessian identities for the log partition. -/
theorem partition_derivatives {p : V} (hp : p ∈ F.domain) (h : V) :
    deriv (fun t : ℝ ↦ F.partition (p + t • h)) 0 =
      ⟪(∫ x, F.statistic x ∂F.law p), h⟫ ∧
    iteratedDeriv 2 (fun t : ℝ ↦ F.partition (p + t • h)) 0 =
      ⟪op (F.information p) h, h⟫ := by
  obtain ⟨_, hm, hv⟩ := F.directional_partition_moments hp h
  exact ⟨hm.trans (F.integral_projection hp h), hv.trans (F.information_form hp h).symm⟩

/-- A symmetric matrix with the same directional variances equals information. -/
theorem information_eq_of_variance {p : V} (hp : p ∈ F.domain)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.IsHermitian)
    (hv : ∀ h : V, Var[F.projection h; F.law p] = ⟪op J h, h⟫) :
    F.information p = J := by
  have hsym (x y : V) : ⟪op (F.information p) x, y⟫ = ⟪op (F.information p) y, x⟫ := by
    simp only [information, StarAlgEquiv.apply_symm_apply, continuousLinearMapOfBilin_apply]
    exact covarianceBilin_comm _ _
  have hsymJ (x y : V) : ⟪op J x, y⟫ = ⟪op J y, x⟫ :=
    (information_inner_comm hJ x y).trans (real_inner_comm _ _)
  have hdiag (x : V) := (F.information_form hp x).trans (hv x)
  apply (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)).injective
  ext x : 1
  apply ext_inner_right ℝ
  intro y
  change ⟪op (F.information p) x, y⟫ = ⟪op J x, y⟫
  have h := hdiag (x + y)
  simp only [map_add, inner_add_left, inner_add_right, hsym y x, hsymJ y x] at h
  linarith only [h, hdiag x, hdiag y]

/-- Minimality at the truth, stated as positive definiteness of the
covariance of the sufficient statistic. -/
@[expose] def MinimalAt (p : V) : Prop := (F.information p).PosDef

theorem regular {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (F.law p)) :
    RegularConcaveLikelihood sample (F.parameter p hp) F.logDensity (F.score p)
      (F.information p) := by
  let _ := F.isProbabilityMeasure_law hp
  refine
    { posDef := hmin
      concave := F.logDensity_concave
      measurable_score := F.measurable_statistic.sub_const _
      square_integrable := ?_
      centered := ?_
      variance := ?_
      pointwise := ?_ }
  · intro h
    simp_rw [F.score_projection hp]
    exact (F.directional_partition_moments hp h).1.sub (memLp_const _)
  · intro h
    simp_rw [F.score_projection hp]
    rw [integral_sub ((F.directional_partition_moments hp h).1.integrable (by norm_num))
      (integrable_const _), integral_const]
    simp [Measure.real]
  · intro h
    simp_rw [F.score_projection hp]
    rw [variance_sub_const (F.directional_partition_moments hp h).1.aestronglyMeasurable,
      F.information_form hp]
  · intro h
    let r (n : ℕ) :=
      F.partition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - F.partition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ y, F.projection h y ∂F.law p
    have hlim := F.partition_rootN_expansion hp h
    rw [← F.information_form hp] at hlim
    have hconst : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (n : ℝ) * r n) atTop
        (fun _ ↦ ⟪op (F.information p) h, h⟫ / 2) :=
      tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ hlim)
    refine hconst.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) EventuallyEq.rfl
    change (n : ℝ) * r n = (∑ i ∈ Finset.range n, (F.logDensity (sample.obs i ω) p -
      F.logDensity (sample.obs i ω) (p + (Real.sqrt (n : ℝ))⁻¹ • h))) +
      ⟪normalizedScore sample (F.score p) n ω, h⟫
    rw [normalizedScore, real_inner_smul_left, sum_inner, Finset.mul_sum, ← Finset.sum_add_distrib]
    have he (x : X) (t : ℝ) :
        F.logDensity x p - F.logDensity x (p + t • h) + t * ⟪F.score p x, h⟫ =
          F.partition (p + t • h) - F.partition p - t * ∫ y, F.projection h y ∂F.law p := by
      rw [F.score_projection hp, F.line_logDensity]
      ring
    simp_rw [he]
    simp [r, nsmul_eq_mul]
    ring

/-- Every measurable sequence maximizing with probability tending to one is
consistent and has the centered root-sample-size Gaussian limit with
inverse true information. -/
theorem mle_limit {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (F.law p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample F.logDensity F.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (F.information p) :=
  ((F.regular hp hmin sample).mle_limit m hmax).2

private theorem population_gap {p q : V} (hp : p ∈ F.domain) (hq : q ∈ F.domain)
    (hmin : F.MinimalAt p) (hne : q ≠ p) :
    0 < F.partition q - F.partition p - ⟪∫ x, F.statistic x ∂F.law p, q - p⟫ := by
  let h := q - p
  have hpos : 0 < Var[F.projection h; F.law p] / 2 := by
    rw [← F.information_form hp, real_inner_comm, Matrix.inner_toEuclideanCLM]
    apply div_pos _ (by norm_num)
    exact hmin.dotProduct_mulVec_pos (show WithLp.ofLp h ≠ 0 from fun he ↦
      hne (sub_eq_zero.mp (WithLp.ofLp_injective 2 he)))
  have hl := (F.partition_rootN_expansion hp h).eventually (Ioi_mem_nhds hpos)
  obtain ⟨n, hl, hn⟩ := (hl.and (eventually_ge_atTop (1 : ℕ))).exists
  let t := (Real.sqrt (n : ℝ))⁻¹
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have ht : 0 < t := by dsimp [t]; positivity
  have ht₁ : t ≤ 1 := inv_le_one_of_one_le₀
    (by simpa using Real.sqrt_le_sqrt hn')
  have hc := F.partition_convex.2 hp hq (sub_nonneg.mpr ht₁) ht.le (sub_add_cancel 1 t)
  change F.partition ((1 - t) • p + t • q) ≤ (1 - t) * F.partition p + t * F.partition q at hc
  rw [show (1 - t) • p + t • q = p + t • h by dsimp [h]; module] at hc
  have hr : 0 < F.partition (p + t • h) - F.partition p -
      t * ∫ x, F.projection h x ∂F.law p := by
    exact pos_of_mul_pos_right hl (Nat.cast_nonneg n)
  rw [F.integral_projection hp] at hr
  change 0 < F.partition q - F.partition p - ⟪∫ x, F.statistic x ∂F.law p, h⟫
  by_contra! hn
  have hnonpos := mul_nonpos_of_nonneg_of_nonpos ht.le hn
  nlinarith only [hc, hr, hnonpos]

/-- For means in a neighborhood of the true mean, the natural likelihood
criterion attains its maximum on the open parameter domain. -/
theorem eventually_attains {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p) :
    ∀ᶠ z in 𝓝 (∫ x, F.statistic x ∂F.law p),
      ∃ q ∈ F.domain, IsMinOn (fun q ↦ F.partition q - ⟪z, q⟫) F.domain q := by
  let m := ∫ x, F.statistic x ∂F.law p
  obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp (F.isOpen_domain.mem_nhds hp)
  let δ := r / 2
  have hδ : 0 < δ := by positivity
  have hB : Metric.closedBall p δ ⊆ F.domain := fun q hq ↦ hball
    (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt (by dsimp [δ]; linarith)))
  let gap (q : V) := F.partition q - F.partition p - ⟪m, q - p⟫
  have hg : ContinuousOn gap F.domain :=
    ((F.partition_convex.continuousOn F.isOpen_domain).sub continuousOn_const).sub
      (show Continuous (fun q : V ↦ ⟪m, q - p⟫) by fun_prop).continuousOn
  have hS : Metric.sphere p δ ⊆ F.domain := Metric.sphere_subset_closedBall.trans hB
  have gap_pos (q : V) (hq : q ∈ Metric.sphere p δ) : 0 < gap q := by
    apply F.population_gap hp (hS hq) hmin
    rintro rfl
    have := Metric.mem_sphere.mp hq
    simp at this
    linarith
  have hb : ∃ c > 0, ∀ q ∈ Metric.sphere p δ, c ≤ gap q := by
    by_cases h : (Metric.sphere p δ).Nonempty
    · obtain ⟨q, hq, hminq⟩ := (isCompact_sphere p δ).exists_isMinOn h (hg.mono hS)
      exact ⟨gap q, gap_pos q hq, fun _ hu ↦ hminq hu⟩
    · exact ⟨1, zero_lt_one, fun q hq ↦ (h ⟨q, hq⟩).elim⟩
  obtain ⟨c, hc, hgap⟩ := hb
  filter_upwards [Metric.ball_mem_nhds m (show 0 < c / δ by positivity)] with z hz
  let K (q : V) := F.partition q - ⟪z, q⟫
  have hK : ConvexOn ℝ F.domain K := by
    refine ⟨F.convex_domain, ?_⟩
    intro x hx y hy a b ha hb hab
    have hh := F.partition_convex.2 hx hy ha hb hab
    change F.partition (a • x + b • y) ≤ a * F.partition x + b * F.partition y at hh
    simp only [K, inner_add_right, real_inner_smul_right, smul_eq_mul]
    linarith
  have hbnd (q : V) (hq : q ∈ Metric.sphere p δ) : K p < K q := by
    have hn : ‖q - p‖ = δ := by simpa only [Metric.mem_sphere, dist_eq_norm] using hq
    have hz' : ‖z - m‖ < c / δ := by simpa only [Metric.mem_ball, dist_eq_norm] using hz
    have hi := real_inner_le_norm (z - m) (q - p)
    rw [hn] at hi
    have hlt := (lt_div_iff₀ hδ).mp hz'
    have hle := hgap q hq
    simp only [inner_sub_left, inner_sub_right] at hi
    dsimp [K, gap] at *
    simp only [inner_sub_right] at hle
    linarith
  have hpB : p ∈ Metric.closedBall p δ := Metric.mem_closedBall_self hδ.le
  obtain ⟨q, hq, hqmin⟩ := (isCompact_closedBall p δ).exists_isMinOn ⟨p, hpB⟩
    ((hK.continuousOn F.isOpen_domain).mono hB)
  have hq' := dist_lt_of_min_on_of_sphere_lt (hK.subset hB (convex_closedBall p δ)) hpB hq
    hqmin hδ (fun y hy _ ↦ hbnd y hy)
  refine ⟨q, hB hq, ?_⟩
  refine IsMinOn.of_isLocalMinOn_of_convexOn (hB hq) ?_ hK
  exact (Filter.mem_of_superset (mem_nhdsWithin_of_mem_nhds
    (Metric.isOpen_ball.mem_nhds (show q ∈ Metric.ball p δ from hq')))
      (fun y hy ↦ hqmin (Metric.ball_subset_closedBall hy)))

/-- An interior minimal family has a global likelihood maximizer for all
sufficiently large sample sizes almost surely. -/
theorem ae_eventually_exists_mle {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (F.law p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∃ q ∈ F.domain, IsMaxOn (sampleLogLikelihood sample F.logDensity n ω) F.domain q := by
  let _ := F.isProbabilityMeasure_law hp
  let Y (i : ℕ) := F.statistic ∘ sample.obs i
  have hy (i : ℕ) : HasLaw (Y i) ((F.law p).map F.statistic) P :=
    (show HasLaw F.statistic ((F.law p).map F.statistic) (F.law p) from
      ⟨F.measurable_statistic.aemeasurable, rfl⟩).comp (sample.law i)
  have hs := strong_law_ae Y
    ((sample.law 0).integrable_comp ((F.statistic_memLp hp).integrable (by norm_num)))
    (fun i j hij ↦
      (sample.independent.indepFun hij).comp F.measurable_statistic F.measurable_statistic)
    (fun i ↦ (hy i).identDistrib (hy 0))
  rw [(sample.law 0).integral_comp F.measurable_statistic.aestronglyMeasurable] at hs
  filter_upwards [hs] with ω hω
  filter_upwards [hω.eventually (F.eventually_attains hp hmin), eventually_gt_atTop (0 : ℕ)]
    with n hn hpos
  obtain ⟨q, hq, hqmin⟩ := hn
  refine ⟨q, hq, fun y hy ↦ ?_⟩
  have he (u : V) : sampleLogLikelihood sample F.logDensity n ω u =
      -(n : ℝ) * (F.partition u - ⟪(n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, Y i ω, u⟫) := by
    simp only [sampleLogLikelihood, logDensity, Y, Function.comp_apply, Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_range, nsmul_eq_mul, real_inner_smul_left, sum_inner]
    field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hpos.ne']
    ring
  change sampleLogLikelihood sample F.logDensity n ω y ≤
    sampleLogLikelihood sample F.logDensity n ω q
  rw [he, he]
  exact mul_le_mul_of_nonpos_left (hqmin hy) (neg_nonpos.mpr (Nat.cast_nonneg n))

end Model
end Asymptotics.ExpFamily

end
