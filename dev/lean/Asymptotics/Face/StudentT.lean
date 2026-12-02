module

public import Asymptotics.Face.Local
public import Asymptotics.Special.Binet
public import Asymptotics.Reparam.Delta
public import Asymptotics.Face.Halfspace
public import Mathlib.Analysis.SpecialFunctions.Gamma.Basic

import Mathlib.Probability.Moments.MGFAnalytic
import Mathlib.Probability.Distributions.Gaussian.Fernique
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import Mathlib.Analysis.Calculus.Deriv.Polynomial
import Mathlib.Analysis.Calculus.FDeriv.Pow
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)

-- Standardized truth; other normal truths are obtained by an affine change.
@[expose] def domain : Set V := {p | 0 ≤ p 2 ∧ p 2 ≤ 1}

@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ :=
  let z := (x-p 0) * Real.exp (-p 1)
  let t := p 2
  let base := -p 1 - Real.log (2*Real.pi)/2
  if t = 0 then base - z^2/2 else
    base + Real.log (Real.Gamma ((t⁻¹+1)/2)) -
      Real.log (Real.Gamma (t⁻¹/2)) - Real.log (t⁻¹/2)/2 -
      (t⁻¹+1)*Real.log (1+t*z^2)/2

@[expose] noncomputable def score (x : ℝ) : V :=
  WithLp.toLp 2 ![x, x^2-1, (x^4-2*x^2-1)/4]

noncomputable def axis (i : Fin 3) : V := EuclideanSpace.single i 1

theorem axis_inner (i : Fin 3) (x : V) : ⟪axis i, x⟫ = x i := by
  simp [axis, EuclideanSpace.inner_single_left]

/-- An ambient differentiable extension near the normal point; away from the
closed Student model it is only a local analytic device. -/
@[expose] noncomputable def logDensityExt (x : ℝ) (p : V) : ℝ :=
  let z := (x-p 0) * Real.exp (-p 1)
  let t := p 2
  let base := -p 1 - Real.log (2*Real.pi)/2
  base + Binet.tRatioExt t -
    (1+t)*z^2*Binet.logQuot (t*z^2)/2

theorem logDensityExt_eq (x : ℝ) {p : V} (hp : p ∈ domain) :
    logDensityExt x p = logDensity x p := by
  have ht : 0 ≤ p 2 := hp.1
  unfold logDensityExt logDensity
  dsimp only
  by_cases h : p 2 = 0
  · simp [h, Binet.logQuot_zero, Binet.tRatioExt_zero]
  · have ht' : 0 < p 2 := lt_of_le_of_ne ht (Ne.symm h)
    rw [ite_eq_right h, Binet.tRatioExt_identity ht']
    let z := (x-p 0)*Real.exp (-p 1)
    change -p 1 - Real.log (2*Real.pi)/2 + Binet.tRatio (p 2) -
      (1+p 2)*z^2*Binet.logQuot (p 2*z^2)/2 =
      -p 1 - Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2 -
        ((p 2)⁻¹+1)*Real.log (1+p 2*z^2)/2
    by_cases hz : z = 0
    · simp [hz, Binet.tRatio]
      ring
    · rw [Binet.logQuot_formula (mul_ne_zero h (pow_ne_zero 2 hz))]
      unfold Binet.tRatio
      change _ = -p 1 - Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2 -
        ((p 2)⁻¹+1)*Real.log (1+p 2*z^2)/2
      field_simp [h, hz]
      ring

private theorem coord_hasFDeriv (i : Fin 3) :
    HasFDerivAt (fun p : V ↦ p i) (innerSL ℝ (axis i)) (0 : V) := by
  have he : (fun p : V ↦ p i) = innerSL ℝ (axis i) := by
    funext p
    exact (axis_inner i p).symm
  rw [he]
  exact ContinuousLinearMap.hasFDerivAt _

/-- The ordinary location, log-scale and inverse-df score at the normal truth. -/
theorem logDensityExt_hasFDeriv (x : ℝ) :
    HasFDerivAt (logDensityExt x) (innerSL ℝ (score x)) (0 : V) := by
  let z (p : V) := (x-p 0)*Real.exp (-p 1)
  let t (p : V) := p 2
  have ht : HasFDerivAt t (innerSL ℝ (axis 2)) (0 : V) := coord_hasFDeriv 2
  have hz := ((coord_hasFDeriv 0).const_sub x).mul ((coord_hasFDeriv 1).neg.exp)
  have hz' : HasFDerivAt z (-(innerSL ℝ (axis 0)) - x • innerSL ℝ (axis 1)) (0 : V) := by
    convert hz using 1 <;> first | rfl | (ext p; simp; ring)
  have harg := ht.mul (hz'.pow 2)
  have harg' : HasFDerivAt (fun p ↦ t p*z p^2) (x^2 • innerSL ℝ (axis 2)) (0 : V) := by
    convert harg using 1 <;> first | rfl | (ext p; simp [z,t])
  have hlog : HasDerivAt Binet.logQuot (-1/2) ((fun p ↦ t p*z p^2) 0) := by
    simpa [z,t] using Binet.logQuot_first
  have hratio : HasDerivAt Binet.tRatioExt (-1/4) (t 0) := by
    simpa [t] using Binet.tRatioExt_first
  have hq := hlog.comp_hasFDerivAt 0 harg'
  have hr := hratio.comp_hasFDerivAt 0 ht
  have hkernel := ((ht.const_add 1).mul (hz'.pow 2)).mul hq
  have h := (((coord_hasFDeriv 1).neg.sub_const (Real.log (2*Real.pi)/2)).add hr).sub
    (hkernel.const_mul (1/2))
  convert h using 1
  · funext p
    simp [logDensityExt, z, t, Function.comp_def]
    ring
  · ext p
    simp [z, t, axis, Binet.logQuot_zero,
      PiLp.inner_apply, Fin.sum_univ_three, score]
    ring

theorem logDensity_hasFDerivWithin (x : ℝ) :
    HasFDerivWithinAt (logDensity x) (innerSL ℝ (score x)) domain (0 : V) := by
  apply (logDensityExt_hasFDeriv x).hasFDerivWithinAt.congr
    (fun p hp ↦ (logDensityExt_eq x hp).symm)
  exact (logDensityExt_eq x (by simp [domain] : (0 : V) ∈ domain)).symm

-- Information as a sum of rank-one maps in Hermite coordinates.
noncomputable def information : V →L[ℝ] V :=
  (innerSL ℝ (axis 0)).smulRight (axis 0) +
    (2 : ℝ) • (innerSL ℝ (axis 1 + axis 2)).smulRight (axis 1 + axis 2) +
    (3/2 : ℝ) • (innerSL ℝ (axis 2)).smulRight (axis 2)

theorem information_inner (x y : V) :
    ⟪information x, y⟫ =
      x 0*y 0 + 2*(x 1+x 2)*(y 1+y 2) + (3/2)*x 2*y 2 := by
  simp only [information, add_apply, ContinuousLinearMap.smulRight_apply,
    innerSL_apply_apply, inner_add_left, real_inner_smul_left, axis_inner]
  simp only [smul_apply, ContinuousLinearMap.smulRight_apply, innerSL_apply_apply,
    inner_add_left, real_inner_smul_left, axis_inner]
  ring

noncomputable def positiveInformation : Information information where
  symmetric x y := by simp only [information_inner]; ring
  curvature := 1/4
  positive := by norm_num
  lower x := by
    rw [information_inner, EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_three]
    nlinarith [sq_nonneg (x 0), sq_nonneg (x 1 + x 2), sq_nonneg (x 1 + 2*x 2)]

theorem domain_convex : Convex ℝ domain := by
  intro x hx y hy a b ha hb hab
  obtain ⟨hx₀,hx₁⟩ := hx
  obtain ⟨hy₀,hy₁⟩ := hy
  change 0 ≤ a*x 2+b*y 2 ∧ a*x 2+b*y 2 ≤ 1
  constructor
  · positivity
  · nlinarith [mul_nonneg ha (sub_nonneg.mpr hx₁), mul_nonneg hb (sub_nonneg.mpr hy₁)]

theorem truth_mem : (0 : V) ∈ domain := by simp [domain]

noncomputable def inverseScore (z : V) : V :=
  WithLp.toLp 2 ![z 0, z 1/2 - (2/3)*(z 2-z 1), (2/3)*(z 2-z 1)]

theorem information_inverseScore (z : V) : information (inverseScore z) = z := by
  apply ext_inner_right ℝ
  intro y
  rw [information_inner, PiLp.inner_apply, Fin.sum_univ_three]
  simp [inverseScore]
  ring

theorem tangent_eq : tangent domain (0 : V) = {h : V | 0 ≤ ⟪axis 2,h⟫} := by
  have hloc (n : ℕ) (h : V) : h ∈ localDomain domain (0 : V) n ↔
      0 ≤ (scale n)⁻¹*h 2 ∧ (scale n)⁻¹*h 2 ≤ 1 := by
    change localMap (0 : V) n h ∈ domain ↔ _
    rw [localMap_apply, zero_add]
    rfl
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const (continuous_const.inner continuous_id))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    rw [mem_ofPred_eq, axis_inner]
    exact nonneg_of_mul_nonneg_right ((hloc n h).mp hn).1 (inv_pos.mpr (scale_pos n))
  · intro h hh
    rw [mem_ofPred_eq, axis_inner] at hh
    have ht : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have hm : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹ * h 2) atTop (𝓝 0) := by
      simpa using ht.mul_const (h 2)
    obtain ⟨n,hn,hlt⟩ := ((eventually_gt_atTop (0 : ℕ)).and
      (hm.eventually (Iio_mem_nhds (by norm_num : (0 : ℝ) < 1)))).exists
    exact subset_closure (mem_iUnion.mpr ⟨n,(hloc n h).mpr
      ⟨mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh,
       by simpa only [scale_eq hn] using hlt.le⟩⟩)

noncomputable def projected (z : V) : V :=
  let t := max 0 ((2/3)*(z 2-z 1))
  WithLp.toLp 2 ![z 0,z 1/2-t,t]

theorem projected_eq (z : V) :
    argmax (C := tangent domain (0 : V)) isClosed_closure (zero_mem_tangent domain 0 truth_mem) positiveInformation z =
      projected z := by
  let b := inverseScore z
  let w := inverseScore (axis 2)
  have hd : 0 < ⟪axis 2,w⟫ := by
    rw [axis_inner]
    norm_num [w,inverseScore,axis]
  obtain ⟨hu,hm,_,_,_,_⟩ := halfspace_quadratic positiveInformation
    (information_inverseScore z) (information_inverseScore (axis 2)) hd
  obtain ⟨ha,ham⟩ := argmax_spec (C := tangent domain (0 : V))
    isClosed_closure (zero_mem_tangent domain 0 truth_mem) positiveInformation z
  rw [argmax_unique (tangent_convex domain 0 domain_convex truth_mem) positiveInformation ha
    (tangent_eq ▸ hu) ham (tangent_eq ▸ hm)]
  apply WithLp.ofLp_injective
  funext i
  simp only [axis_inner]
  fin_cases i <;> simp [projected,inverseScore,axis] <;>
    rcases le_total 0 ((2/3 : ℝ)*(z 2-z 1)) with h | h
  all_goals first | simp [max_eq_right h, max_eq_left (neg_nonpos.mpr h)] |
    simp [max_eq_left h, max_eq_right (neg_nonneg.mpr h)] 

theorem mle_limit {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    (sample : IIDSample P (gaussianReal 0 1)) {Z : Ω' → V}
    (hCLT : TendstoInDistribution (normalizedScore sample score) atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate 0)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω 0) P) :
    TendstoInDistribution (rootNError m.estimate 0) atTop (projected ∘ Z) (fun _ ↦ P) Q := by
  have h := (local_mle_limit domain_convex truth_mem positiveInformation hCLT hexp hrel
    m hmax hcons hℓm).1
  exact h.congr (fun _ ↦ ae_of_all P fun _ ↦ rfl)
    (ae_of_all Q fun ω ↦ projected_eq (Z ω))

theorem escape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (statistic : ℕ → Ω → ℝ)
    (m : EstimatorSequence Ω V) {v : ℝ≥0} (hv : v ≠ 0)
    (hCLT : TendstoInDistribution (statistic) atTop id
      (fun _ ↦ P) (gaussianReal 0 v))
    (hbridge : Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ statistic n ω ≤ 0)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 0}) atTop (𝓝 (1 / 2)) := by
  let A (n : ℕ) := {ω | m.estimate n ω 2 = 0}
  let B (n : ℕ) := {ω | statistic n ω ≤ 0}
  let C (n : ℕ) := {ω | ¬ (m.estimate n ω 2 = 0 ↔ statistic n ω ≤ 0)}
  have hb := gaussian_sign_probability hv hCLT
  have ha (n : ℕ) : P (A n) ≤ P (B n) + P (C n) := by
    refine (measure_mono (t := B n ∪ C n) ?_).trans (measure_union_le _ _)
    intro ω hw
    by_cases h : ω ∈ B n
    · exact Or.inl h
    · exact Or.inr (fun he ↦ h (he.mp hw))
  have hb' (n : ℕ) : P (B n) ≤ P (A n) + P (C n) := by
    refine (measure_mono (t := A n ∪ C n) ?_).trans (measure_union_le _ _)
    intro ω hw
    by_cases h : ω ∈ A n
    · exact Or.inl h
    · exact Or.inr (fun he ↦ h (he.mpr hw))
  have hl (n : ℕ) : P (B n) - P (C n) ≤ P (A n) := by
    exact tsub_le_iff_right.mpr (hb' n)
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using ENNReal.Tendsto.sub hb hbridge (Or.inr (by simp)))
    (by simpa using hb.add hbridge)
    (Eventually.of_forall hl) (Eventually.of_forall ha)


noncomputable def normalMgfFactor : ℕ → Polynomial ℝ
  | 0 => 1
  | n + 1 => (normalMgfFactor n).derivative + Polynomial.X * normalMgfFactor n

theorem gaussian_moment (n : ℕ) :
    (∫ y : ℝ, y^n ∂gaussianReal 0 1) = (normalMgfFactor n).eval 0 := by
  have hm : mgf id (gaussianReal 0 1) = fun t ↦ Real.exp (t^2 / 2) := by
    funext t
    simpa using mgf_gaussianReal (μ := 0) (v := 1) (X := id) (by simp) t
  have hiter (n : ℕ) : iteratedDeriv n (fun t : ℝ ↦ Real.exp (t^2 / 2)) =
      fun t ↦ (normalMgfFactor n).eval t * Real.exp (t^2 / 2) := by
    induction n with
    | zero => simp [normalMgfFactor]
    | succ n ih =>
      rw [iteratedDeriv_succ, ih]
      funext t
      have hd : HasDerivAt (fun u : ℝ ↦ Real.exp (u^2 / 2)) (t * Real.exp (t^2 / 2)) t := by
        convert (((hasDerivAt_id t).pow 2).div_const 2).exp using 1
        · rfl
        · change t * Real.exp (t^2 / 2) = Real.exp (t^2 / 2) * ((2 * t ^ 1 * 1) / 2)
          ring
      have h := ((normalMgfFactor n).hasDerivAt t).mul hd
      change HasDerivAt (fun t ↦ (normalMgfFactor n).eval t * Real.exp (t^2 / 2)) _ t at h
      rw [h.deriv]
      simp [normalMgfFactor]
      ring
  have h := iteratedDeriv_mgf_zero (X := id)
    (by simp : (0 : ℝ) ∈ _root_.interior (integrableExpSet id (gaussianReal 0 1))) n
  rw [hm, hiter] at h
  simpa [id] using h.symm


theorem gaussian_even_moments :
    (∫ y : ℝ, y^2 ∂gaussianReal 0 1) = 1 ∧
    (∫ y : ℝ, y^4 ∂gaussianReal 0 1) = 3 ∧
    (∫ y : ℝ, y^6 ∂gaussianReal 0 1) = 15 ∧
    (∫ y : ℝ, y^8 ∂gaussianReal 0 1) = 105 := by
  simp only [gaussian_moment]
  norm_num [normalMgfFactor]

theorem gaussian_power_integrable (n : ℕ) :
    Integrable (fun y : ℝ ↦ y^n) (gaussianReal 0 1) :=
  integrable_pow_of_mem_interior_integrableExpSet
    (X := id) (by simp : (0 : ℝ) ∈ _root_.interior (integrableExpSet id (gaussianReal 0 1))) n

theorem score_mean (i : Fin 3) : (∫ y, score y i ∂gaussianReal 0 1) = 0 := by
  fin_cases i
  · change (∫ y : ℝ, y ∂gaussianReal 0 1) = 0
    rw [show (fun y : ℝ ↦ y) = fun y : ℝ ↦ y^1 by funext y; simp]
    rw [gaussian_moment]
    norm_num [normalMgfFactor]
  · change (∫ y : ℝ, y^2-1 ∂gaussianReal 0 1) = 0
    rw [integral_sub (gaussian_power_integrable 2) (integrable_const _), gaussian_moment]
    norm_num [normalMgfFactor]
  · change (∫ y : ℝ, (y^4-2*y^2-1)/4 ∂gaussianReal 0 1) = 0
    have h : Integrable (fun y : ℝ ↦ y^4-2*y^2) (gaussianReal 0 1) :=
      (gaussian_power_integrable 4).sub ((gaussian_power_integrable 2).const_mul 2)
    rw [integral_div, integral_sub h (integrable_const _),
      integral_sub (gaussian_power_integrable 4) ((gaussian_power_integrable 2).const_mul 2),
      integral_const_mul, gaussian_moment, gaussian_moment]
    norm_num [normalMgfFactor]

private noncomputable def scorePoly (i : Fin 3) : Polynomial ℝ :=
  ![Polynomial.X, Polynomial.X^2-1,
    (Polynomial.X^4-2*Polynomial.X^2-1)*Polynomial.C (1/4)] i

private theorem scorePoly_eval (i : Fin 3) (x : ℝ) :
    (scorePoly i).eval x = score x i := by
  fin_cases i <;> simp [scorePoly, score] <;> ring

private theorem gaussian_poly_integrable (p : Polynomial ℝ) :
    Integrable (fun x ↦ p.eval x) (gaussianReal 0 1) := by
  induction p using Polynomial.induction_on' with
  | add p q hp hq =>
    have h : (fun x ↦ (p+q).eval x) = (fun x ↦ p.eval x) + (fun x ↦ q.eval x) := by
      funext x; simp
    rw [h]
    exact hp.add hq
  | monomial n a =>
    simpa only [Polynomial.eval_monomial] using (gaussian_power_integrable n).const_mul a

theorem score_memLp (i : Fin 3) :
    MemLp (fun x ↦ score x i) 2 (gaussianReal 0 1) := by
  rw [show (fun x ↦ score x i) = fun x ↦ (scorePoly i).eval x by
    funext x; exact (scorePoly_eval i x).symm]
  refine (memLp_two_iff_integrable_sq (by fun_prop)).mpr ?_
  rw [show (fun x ↦ (scorePoly i).eval x ^ 2) = fun x ↦ (scorePoly i ^ 2).eval x by
    funext x; simp]
  exact gaussian_poly_integrable (scorePoly i ^ 2)

private noncomputable def Epoly (p : Polynomial ℝ) : ℝ :=
  ∫ x, p.eval x ∂gaussianReal 0 1

private theorem Epoly_add (p q : Polynomial ℝ) : Epoly (p+q) = Epoly p + Epoly q := by
  unfold Epoly
  simp only [Polynomial.eval_add, integral_add (gaussian_poly_integrable p) (gaussian_poly_integrable q)]

private theorem Epoly_monomial (n : ℕ) (c : ℝ) :
    Epoly (Polynomial.monomial n c) = c*(normalMgfFactor n).eval 0 := by
  unfold Epoly
  simp only [Polynomial.eval_monomial, integral_const_mul, gaussian_moment]

-- Explicit Hermite polynomial products, evaluated under the standard normal.
private theorem Epoly_score_products (i j : Fin 3) :
    Epoly (scorePoly i * scorePoly j) =
      ⟪information (axis i), axis j⟫ := by
  have e00 : Epoly (scorePoly 0*scorePoly 0) = 1 := by
    rw [show scorePoly 0*scorePoly 0 = Polynomial.monomial 2 1 by
      apply Polynomial.funext
      intro x
      simp [scorePoly]; ring]
    simp only [Epoly_monomial]
    norm_num [normalMgfFactor]
  have e01 : Epoly (scorePoly 0*scorePoly 1) = 0 := by
    rw [show scorePoly 0*scorePoly 1 = Polynomial.monomial 3 1 + Polynomial.monomial 1 (-1) by
      apply Polynomial.funext
      intro x
      simp [scorePoly]; ring]
    simp only [Epoly_add, Epoly_monomial]
    norm_num [normalMgfFactor]
  have e02 : Epoly (scorePoly 0*scorePoly 2) = 0 := by
    rw [show scorePoly 0*scorePoly 2 = Polynomial.monomial 5 (1/4) +
        Polynomial.monomial 3 (-1/2) + Polynomial.monomial 1 (-1/4) by
      apply Polynomial.funext
      intro x
      simp [scorePoly]; ring]
    simp only [Epoly_add, Epoly_monomial]
    norm_num [normalMgfFactor]
  have e11 : Epoly (scorePoly 1*scorePoly 1) = 2 := by
    rw [show scorePoly 1*scorePoly 1 = Polynomial.monomial 4 1 +
        Polynomial.monomial 2 (-2) + Polynomial.monomial 0 1 by
      apply Polynomial.funext
      intro x
      simp [scorePoly]; ring]
    simp only [Epoly_add, Epoly_monomial]
    norm_num [normalMgfFactor]
  have e12 : Epoly (scorePoly 1*scorePoly 2) = 2 := by
    rw [show scorePoly 1*scorePoly 2 = Polynomial.monomial 6 (1/4) +
        Polynomial.monomial 4 (-3/4) + Polynomial.monomial 2 (1/4) +
        Polynomial.monomial 0 (1/4) by
      apply Polynomial.funext
      intro x
      simp [scorePoly]; ring]
    simp only [Epoly_add, Epoly_monomial]
    norm_num [normalMgfFactor]
  have e22 : Epoly (scorePoly 2*scorePoly 2) = 7/2 := by
    rw [show scorePoly 2*scorePoly 2 = Polynomial.monomial 8 (1/16) +
        Polynomial.monomial 6 (-1/4) + Polynomial.monomial 4 (1/8) +
        Polynomial.monomial 2 (1/4) + Polynomial.monomial 0 (1/16) by
      apply Polynomial.funext
      intro x
      simp [scorePoly]; ring]
    simp only [Epoly_add, Epoly_monomial]
    norm_num [normalMgfFactor]
  fin_cases i <;> fin_cases j <;>
    norm_num [information_inner, axis, e00, e01, e02, e11, e12, e22,
      mul_comm (scorePoly 1) (scorePoly 0), mul_comm (scorePoly 2) (scorePoly 0),
      mul_comm (scorePoly 2) (scorePoly 1)]

theorem score_covariance (i j : Fin 3) :
    cov[fun x ↦ score x i, fun x ↦ score x j; gaussianReal 0 1] =
      ⟪information (axis i), axis j⟫ := by
  rw [covariance_eq_sub (score_memLp i) (score_memLp j), score_mean, score_mean, mul_zero, sub_zero]
  have h := Epoly_score_products i j
  change (∫ x, score x i * score x j ∂gaussianReal 0 1) = _
  simpa only [Epoly, Polynomial.eval_mul, scorePoly_eval] using h

theorem score_continuous : Continuous score := by
  unfold score
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

theorem projection_memLp (v : V) :
    MemLp (fun x ↦ ⟪score x, v⟫) 2 (gaussianReal 0 1) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp i).mul_const (v i)

theorem projection_mean (v : V) :
    (∫ x, ⟪score x,v⟫ ∂gaussianReal 0 1) = 0 := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp i).integrable (by norm_num)).mul_const _)]
  simp [integral_mul_const, score_mean]

noncomputable def informationMatrix : Matrix (Fin 3) (Fin 3) ℝ :=
  ![![1,0,0], ![0,2,2], ![0,2,7/2]]

theorem informationMatrix_entry (i j : Fin 3) :
    informationMatrix i j = ⟪information (axis i), axis j⟫ := by
  fin_cases i <;> fin_cases j <;> norm_num [informationMatrix, information_inner, axis]

theorem informationMatrix_operator :
    Matrix.toEuclideanCLM (𝕜 := ℝ) informationMatrix = information := by
  apply ContinuousLinearMap.ext
  intro x
  apply ext_inner_right ℝ
  intro y
  rw [information_inner, real_inner_comm y (Matrix.toEuclideanCLM (𝕜 := ℝ) informationMatrix x), Matrix.inner_toEuclideanCLM]
  simp [informationMatrix, Matrix.mulVec, dotProduct, Fin.sum_univ_three]
  ring

theorem informationMatrix_posDef : informationMatrix.PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · change informationMatrix.conjTranspose = informationMatrix
    apply Matrix.ext
    intro i j
    rw [Matrix.conjTranspose_apply]
    fin_cases i <;> fin_cases j <;> norm_num [informationMatrix]
  · intro x hx
    let v : V := WithLp.toLp 2 x
    have h : v ≠ 0 := fun h ↦ hx (congrArg WithLp.ofLp h)
    have hp : 0 < ⟪information v,v⟫ :=
      (mul_pos positiveInformation.positive (sq_pos_of_pos (norm_pos_iff.mpr h))).trans_le
        (positiveInformation.lower v)
    rw [← informationMatrix_operator, real_inner_comm,
      Matrix.inner_toEuclideanCLM] at hp
    simpa [v] using hp

theorem projection_variance (v : V) :
    Var[fun x ↦ ⟪score x,v⟫; gaussianReal 0 1] = ⟪information v,v⟫ := by
  rw [← covariance_self (projection_memLp v).aemeasurable, ← informationMatrix_operator,
    real_inner_comm v (Matrix.toEuclideanCLM (𝕜 := ℝ) informationMatrix v),
    Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (score_memLp i).mul_const (v i))
    (fun i ↦ (score_memLp i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, score_covariance, ← informationMatrix_entry]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by
    have hs : informationMatrix i j = informationMatrix j i := by
      rw [informationMatrix_entry, informationMatrix_entry, positiveInformation.symmetric]
    rw [hs]
    ring

theorem scoreMoments : ScoreMoments (gaussianReal 0 1) score informationMatrix :=
  ⟨informationMatrix_posDef, score_continuous.measurable, projection_memLp, projection_mean,
    fun v ↦ by rw [informationMatrix_operator]; exact projection_variance v⟩

theorem normalizedScore_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (normalizedScore sample score) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 informationMatrix) := by
  let Q := multivariateGaussian (0 : V) informationMatrix
  let H := scoreMoments
  have hZmean (t : V) : (∫ x, ⟪(id : V → V) x, t⟫ ∂Q) = 0 := by
    have he : (fun x : V ↦ ⟪id x, t⟫) = (innerSL ℝ t : V → ℝ) :=
      funext fun x ↦ real_inner_comm t x
    rw [he]
    calc
      _ = innerSL ℝ t (∫ x : V, id x ∂Q) :=
        (innerSL ℝ t).integral_comp_comm (φ := id) IsGaussian.integrable_id
      _ = 0 := by rw [integral_id_multivariateGaussian']; exact map_zero _
  have hZvar (t : V) : Var[fun x ↦ ⟪(id : V → V) x, t⟫; Q] = ⟪information t, t⟫ := by
    have hi : MemLp (id : V → V) 2 Q := IsGaussian.memLp_two_id
    have he : (fun x : V ↦ ⟪id x, t⟫) = (fun x : V ↦ ⟪t, x⟫) :=
      funext fun x ↦ real_inner_comm t x
    rw [he, ← covarianceBilin_self hi,
      covarianceBilin_multivariateGaussian informationMatrix_posDef.posSemidef,
      ← Matrix.inner_toEuclideanCLM, informationMatrix_operator]
    exact real_inner_comm _ _
  refine iid_vector_clt (X := fun n ω ↦ score (sample.obs n ω)) (Z := id) (Q := Q)
    (sample.independent.comp (fun _ ↦ score) (fun _ ↦ H.measurable_score))
    (fun n ↦ (sample.identDistrib n 0).comp H.measurable_score)
    IsGaussian.hasGaussianLaw_id
    (fun t ↦ (sample.law 0).memLp_comp (H.square_integrable t))
    (fun t ↦ ((sample.law 0).integral_comp (H.square_integrable t).aestronglyMeasurable).trans
      (H.centered t))
    hZmean (fun t ↦ ?_)
  rw [hZvar t, ← projection_variance t]
  have hm : Measurable (fun x : ℝ ↦ ⟪score x,t⟫) :=
    (score_continuous.inner continuous_const).measurable
  have hmeas : AEMeasurable (fun ω ↦ ⟪score (sample.obs 0 ω),t⟫) P :=
    hm.comp_aemeasurable (sample.law 0).aemeasurable
  rw [← covariance_self hmeas, (sample.law 0).covariance_fun_comp hm.aemeasurable hm.aemeasurable,
    covariance_self hm.aemeasurable]

/-- The joint Student limit, with its Gaussian score law identified. -/
theorem mle_gaussian_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate 0)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω 0) P) :
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      (multivariateGaussian 0 informationMatrix) :=
  mle_limit sample (normalizedScore_clt sample) hexp hrel m hmax hcons hℓm

-- Canonical limit experiment.
@[expose] noncomputable def gaussianScoreLaw : Measure V := multivariateGaussian 0 informationMatrix

instance : IsProbabilityMeasure gaussianScoreLaw := by
  unfold gaussianScoreLaw; infer_instance

noncomputable def nuisanceAxis : V := (1/2 : ℝ) • axis 1
noncomputable def shapeAxis : V := (2/3 : ℝ) • (axis 2 - axis 1)

theorem nuisanceAxis_inner (z : V) : ⟪nuisanceAxis,z⟫ = z 1/2 := by
  simp [nuisanceAxis, real_inner_smul_left, axis_inner, div_eq_mul_inv, mul_comm]

theorem shapeAxis_inner (z : V) : ⟪shapeAxis,z⟫ = (2/3)*(z 2-z 1) := by
  simp [shapeAxis, real_inner_smul_left, inner_sub_left, axis_inner]

theorem nuisance_gaussian :
    HasLaw (fun z : V ↦ z 1/2) (gaussianReal 0 (1/2)) gaussianScoreLaw := by
  have h := gaussian_information_coordinate informationMatrix_posDef.posSemidef nuisanceAxis
  rw [informationMatrix_operator] at h
  have hv : ⟪nuisanceAxis, information nuisanceAxis⟫ = 1/2 := by
    rw [real_inner_comm, information_inner]
    norm_num [nuisanceAxis, axis]
  rw [hv] at h
  change HasLaw _ _ (multivariateGaussian 0 informationMatrix)
  rw [show (fun z : V ↦ z 1/2) = fun z ↦ ⟪nuisanceAxis,z⟫ from funext fun z ↦ (nuisanceAxis_inner z).symm]
  have hv' : (1/2 : ℝ≥0) = (1/2 : ℝ).toNNReal := by
    apply NNReal.eq
    rw [Real.coe_toNNReal _ (by norm_num)]
    norm_num
  rw [hv']
  exact h

theorem shape_gaussian :
    HasLaw (fun z : V ↦ (2/3)*(z 2-z 1)) (gaussianReal 0 (2/3)) gaussianScoreLaw := by
  have h := gaussian_information_coordinate informationMatrix_posDef.posSemidef shapeAxis
  rw [informationMatrix_operator] at h
  have hv : ⟪shapeAxis, information shapeAxis⟫ = 2/3 := by
    rw [real_inner_comm, information_inner]
    norm_num [shapeAxis, axis]
  rw [hv] at h
  change HasLaw _ _ (multivariateGaussian 0 informationMatrix)
  rw [show (fun z : V ↦ (2/3)*(z 2-z 1)) = fun z ↦ ⟪shapeAxis,z⟫ from funext fun z ↦ (shapeAxis_inner z).symm]
  have hv' : (2/3 : ℝ≥0) = (2/3 : ℝ).toNNReal := by
    apply NNReal.eq
    rw [Real.coe_toNNReal _ (by norm_num)]
    norm_num
  rw [hv']
  exact h

theorem nuisance_shape_independent :
    IndepFun (fun z : V ↦ z 1/2) (fun z : V ↦ (2/3)*(z 2-z 1)) gaussianScoreLaw := by
  let Q := multivariateGaussian (0 : V) informationMatrix
  let L := (innerSL ℝ nuisanceAxis).prod (innerSL ℝ shapeAxis)
  have hG : HasGaussianLaw (fun z : V ↦ (⟪nuisanceAxis,z⟫,⟪shapeAxis,z⟫)) Q := by
    have h := (IsGaussian.hasGaussianLaw_id (μ := Q)).map_of_measurable L L.continuous.measurable
    exact h
  have hcov : cov[fun z : V ↦ ⟪nuisanceAxis,z⟫, fun z : V ↦ ⟪shapeAxis,z⟫; Q] = 0 := by
    rw [← covarianceBilin_apply_eq_cov IsGaussian.memLp_two_id,
      covarianceBilin_multivariateGaussian informationMatrix_posDef.posSemidef,
      ← Matrix.inner_toEuclideanCLM, informationMatrix_operator, real_inner_comm (information shapeAxis) nuisanceAxis, information_inner]
    norm_num [shapeAxis,nuisanceAxis,axis]
  have h := hG.indepFun_of_covariance_eq_zero hcov
  change IndepFun (fun z ↦ ⟪nuisanceAxis,z⟫) (fun z ↦ ⟪shapeAxis,z⟫) Q at h
  simp only [nuisanceAxis_inner, shapeAxis_inner] at h
  exact h

theorem projected_shape_atom :
    (gaussianScoreLaw.map (fun z : V ↦ projected z 2)) {0} = 1/2 := by
  have h := HasLaw.comp (Y := fun t : ℝ ↦ max 0 t)
    ⟨(show Measurable (fun t : ℝ ↦ max 0 t) by fun_prop).aemeasurable, rfl⟩ shape_gaussian
  have he : (fun z : V ↦ projected z 2) = (fun z ↦ max 0 ((2/3)*(z 2-z 1))) := by
    funext z; rfl
  rw [he]
  change (gaussianScoreLaw.map ((fun t : ℝ ↦ max 0 t) ∘ fun z : V ↦ (2/3)*(z 2-z 1))) {0} = _
  rw [h.map_eq]
  exact gaussian_censored_atom _ (by norm_num)

theorem projected_logScale_nonnormal :
    ¬ HasGaussianLaw (fun z : V ↦ projected z 1) gaussianScoreLaw := by
  intro h
  let X : V → ℝ := fun z ↦ z 1/2
  let Y : V → ℝ := fun z ↦ projected z 1
  let T : V → ℝ := fun z ↦ projected z 2
  have hX : HasGaussianLaw X gaussianScoreLaw := nuisance_gaussian.hasGaussianLaw
  have hY : HasGaussianLaw Y gaussianScoreLaw := h
  have he : Y-X = fun z ↦ -T z := by
    funext z
    change z 1/2-max 0 ((2/3)*(z 2-z 1)) - z 1/2 = -max 0 ((2/3)*(z 2-z 1))
    ring
  have hi : IndepFun X (Y-X) gaussianScoreLaw := by
    rw [he]
    exact nuisance_shape_independent.comp (φ := id) (ψ := fun t : ℝ ↦ -max 0 t)
      measurable_id (by fun_prop)
  have hg := hi.hasGaussianLaw_sub_of_sub hX hY
  rw [he] at hg
  have hT : HasGaussianLaw T gaussianScoreLaw := by
    have ht := hg.map_of_measurable (-ContinuousLinearMap.id ℝ ℝ) (by fun_prop)
    apply ht.congr
    exact ae_of_all _ fun z ↦ by simp
  have ha : gaussianScoreLaw.map T {0} = 1/2 := projected_shape_atom
  rw [hT.map_eq_gaussianReal] at ha
  by_cases hv : Var[T; gaussianScoreLaw].toNNReal = 0
  · rw [hv, gaussianReal_zero_var, Measure.dirac_apply' _ (measurableSet_singleton _)] at ha
    by_cases hm : (∫ z, T z ∂gaussianScoreLaw) = 0 <;> simp [hm] at ha
    · have he := congrArg (fun x : ℝ≥0∞ ↦ x.toReal) ha
      norm_num at he
    · have he := congrArg (fun x : ℝ≥0∞ ↦ x.toReal) ha
      norm_num at he
  · let := nullSingletonClass_gaussianReal
        (μ := ∫ z, T z ∂gaussianScoreLaw) hv
    rw [measure_singleton] at ha
    have he := congrArg (fun x : ℝ≥0∞ ↦ x.toReal) ha
    norm_num at he

theorem shape_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : EstimatorSequence Ω V}
    (h : TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ)*m.estimate n ω 2) atTop
      (fun z : V ↦ max 0 ((2/3)*(z 2-z 1))) (fun _ ↦ P) gaussianScoreLaw := by
  have hc := h.continuous_comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)
  exact hc.congr (fun n ↦ ae_of_all P fun ω ↦ by simp [rootNError]) (ae_of_all _ fun _ ↦ rfl)

theorem ordinary_scale_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : EstimatorSequence Ω V}
    (h : TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ)*(Real.exp (m.estimate n ω 1)-1)) atTop
      (fun z : V ↦ z 1/2-max 0 ((2/3)*(z 2-z 1))) (fun _ ↦ P) gaussianScoreLaw := by
  have hd : HasFDerivAt (fun p : V ↦ Real.exp (p 1)) (innerSL ℝ (axis 1)) (0 : V) := by
    simpa using (coord_hasFDeriv 1).exp
  have hm : Measurable (fun p : V ↦ Real.exp (p 1)) :=
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).rexp).measurable
  have hl := Reparam.delta_method hd hm h
  exact hl.congr (fun n ↦ ae_of_all P fun ω ↦ by simp [rootNError, Function.comp_def])
    (ae_of_all _ fun z ↦ by rw [Function.comp_apply, innerSL_apply_apply, axis_inner]; rfl)

theorem location_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : EstimatorSequence Ω V}
    (h : TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ)*m.estimate n ω 0) atTop
      (fun z : V ↦ z 0) (fun _ ↦ P) gaussianScoreLaw := by
  have hc := h.continuous_comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0)
  exact hc.congr (fun n ↦ ae_of_all P fun ω ↦ by simp [rootNError]) (ae_of_all _ fun _ ↦ rfl)

noncomputable def efficientStatistic {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (ω : Ω) : ℝ :=
  (2/3)*(normalizedScore sample score n ω 2-normalizedScore sample score n ω 1)

theorem efficientStatistic_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (efficientStatistic sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2/3)) := by
  have hc := (normalizedScore_clt sample).continuous_comp
    (show Continuous (fun z : V ↦ (2/3)*(z 2-z 1)) by fun_prop)
  have h : TendstoInDistribution (efficientStatistic sample) atTop
      (fun z : V ↦ (2/3)*(z 2-z 1)) (fun _ ↦ P) gaussianScoreLaw := hc
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  convert h.tendsto using 2
  apply congrArg nhds
  apply ProbabilityMeasure.toMeasure_injective
  change (gaussianReal 0 (2/3)).map id = _
  calc
    _ = gaussianReal 0 (2/3) := Measure.map_id
    _ = gaussianScoreLaw.map (fun z : V ↦ (2/3)*(z 2-z 1)) := shape_gaussian.map_eq.symm

theorem escape_probability_of_efficient_bridge {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V)
    (hbridge : Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ efficientStatistic sample n ω ≤ 0)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 0}) atTop (𝓝 (1/2)) :=
  escape_probability (efficientStatistic sample) m (by norm_num) (efficientStatistic_clt sample) hbridge

private theorem gamma_measurable : Measurable Real.Gamma := by
  let poles : Set ℝ := range (fun n : ℕ ↦ -(n : ℝ))
  have hc : ContinuousOn Real.Gamma polesᶜ := by
    intro x hx
    exact (Real.differentiableAt_Gamma fun n hn ↦ hx ⟨n,hn.symm⟩).continuousAt.continuousWithinAt
  exact hc.measurable_of_countable_compl (by
    rw [compl_compl]; exact Set.countable_range (fun n : ℕ ↦ -(n : ℝ)))

theorem logDensity_measurable : Measurable (fun q : ℝ × V ↦ logDensity q.1 q.2) := by
  let z (q : ℝ × V) := (q.1-q.2 0)*Real.exp (-q.2 1)
  let t (q : ℝ × V) := q.2 2
  let base (q : ℝ × V) := -q.2 1-Real.log (2*Real.pi)/2
  have hm (i : Fin 3) : Measurable (fun q : ℝ × V ↦ q.2 i) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).measurable.comp measurable_snd
  have hz : Measurable z := (measurable_fst.sub (hm 0)).mul (hm 1).neg.exp
  have ht : Measurable t := hm 2
  have hb : Measurable base := (hm 1).neg.sub measurable_const
  have h₀ : Measurable (fun q ↦ base q-z q^2/2) :=
    hb.sub ((hz.pow_const 2).div_const 2)
  have h₁ : Measurable (fun q ↦ Real.log (Real.Gamma (((t q)⁻¹+1)/2))) := by
    exact Measurable.log (gamma_measurable.comp ((ht.inv.add_const 1).div_const 2))
  have h₂ : Measurable (fun q ↦ Real.log (Real.Gamma ((t q)⁻¹/2))) :=
    (gamma_measurable.comp (ht.inv.div_const 2)).log
  have h₃ : Measurable (fun q ↦ Real.log ((t q)⁻¹/2)/2) :=
    ((ht.inv.div_const 2).log).div_const 2
  have h₄ : Measurable (fun q ↦ ((t q)⁻¹+1)*Real.log (1+t q*z q^2)/2) :=
    ((ht.inv.add_const 1).mul ((ht.mul (hz.pow_const 2)).const_add 1).log).div_const 2
  exact Measurable.ite (ht (measurableSet_singleton (0 : ℝ))) h₀
    ((((hb.add h₁).sub h₂).sub h₃).sub h₄)

theorem fitted_contrast_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω 0) P := by
  unfold sampleLogLikelihood
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ logDensity_measurable.comp_aemeasurable
    ((sample.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)).sub
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ logDensity_measurable.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk aemeasurable_const))

/-- Closed-model limit with only consistency and expansion hypotheses remaining
besides the maximization-in-probability premise. -/
theorem mle_normal_face {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate 0) :
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw :=
  mle_gaussian_limit sample hexp hrel m hmax hcons (fitted_contrast_measurable sample m)

end Asymptotics.Face.StudentT
