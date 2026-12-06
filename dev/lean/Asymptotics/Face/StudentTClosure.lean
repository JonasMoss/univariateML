module

public import Asymptotics.Face.StudentT
public import Asymptotics.Local.Uniform
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.MeasureTheory.Integral.Prod

set_option linter.style.header false

/-! # Closed-model continuity, identifiability and location-scale transport -/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem logDensity_continuousOn (x : ℝ) : ContinuousOn (logDensity x) domain := by
  let z (p : V) := (x-p 0)*Real.exp (-p 1)
  let t (p : V) := p 2
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have hz : Continuous z := (continuous_const.sub (hc 0)).mul (hc 1).neg.rexp
  have ht : Continuous t := hc 2
  have hq : ContinuousOn Binet.logQuot (Ici 0) := fun u hu ↦
    (Binet.logQuot_analytic (by linarith [show 0 ≤ u from hu] : -1 < u)).continuousAt.continuousWithinAt
  have hr : ContinuousOn Binet.tRatioExt (Ici 0) := fun u hu ↦
    (Binet.tRatioExt_hasDeriv (by linarith [show 0 ≤ u from hu] : -1 < u)).continuousAt.continuousWithinAt
  have hq' := hq.comp (ht.mul (hz.pow 2)).continuousOn
    (fun p (hp : p ∈ domain) ↦ mul_nonneg hp.1 (sq_nonneg _))
  have hr' := hr.comp ht.continuousOn (fun p (hp : p ∈ domain) ↦ hp.1)
  have hbase : ContinuousOn (fun p : V ↦ -p 1-Real.log (2*Real.pi)/2) domain :=
    ((hc 1).neg.sub continuous_const).continuousOn
  have h : ContinuousOn (logDensityExt x) domain :=
    (hbase.add hr').sub ((((continuous_const.add ht).mul (hz.pow 2)).continuousOn.mul hq').div_const 2)
  exact h.congr (fun p hp ↦ (logDensityExt_eq x hp).symm)

noncomputable def observationScore (x : ℝ) (p : V) : ℝ :=
  -(1+p 2)*(x-p 0)*Real.exp (-p 1)^2/
    (1+p 2*((x-p 0)*Real.exp (-p 1))^2)

theorem observationScore_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasDerivAt (fun u ↦ logDensity u p) (observationScore x p) x := by
  let z (u : ℝ) := (u-p 0)*Real.exp (-p 1)
  have hz : HasDerivAt z (Real.exp (-p 1)) x := by
    simpa using ((hasDerivAt_id x).sub_const (p 0)).mul_const (Real.exp (-p 1))
  by_cases ht : p 2 = 0
  · have h := ((hz.pow 2).div_const 2).const_sub (-p 1-Real.log (2*Real.pi)/2)
    have he : (fun u ↦ logDensity u p) = fun u ↦ -p 1-Real.log (2*Real.pi)/2-z u^2/2 := by
      funext u
      simp [logDensity, ht, z]
    rw [he]
    apply h.congr_deriv
    simp [observationScore, ht,z]
    ring
  · have hpos : 0 < 1+p 2*(z x)^2 :=
      lt_of_lt_of_le (by norm_num) (le_add_of_nonneg_right (mul_nonneg hp.1 (sq_nonneg _)))
    have h := ((((hz.pow 2).const_mul (p 2)).const_add 1).log hpos.ne').const_mul
      ((p 2)⁻¹+1)
    have h' := (h.div_const 2).const_sub
      (-p 1-Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2)
    have he : (fun u ↦ logDensity u p) = fun u ↦
      -p 1-Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2 -
        ((p 2)⁻¹+1)*Real.log (1+p 2*z u^2)/2 := by
      funext u
      simp [logDensity, ht,z]
    rw [he]
    apply h'.congr_deriv
    unfold observationScore
    change _ = -(1+p 2)*(x-p 0)*Real.exp (-p 1)^2/(1+p 2*(z x)^2)
    simp only [Pi.pow_apply]
    field_simp [hpos.ne',ht]
    unfold z
    ring

/-- The closed Student model cannot represent a standard normal at any
other parameter. This is an equality-of-log-densities statement. -/
theorem logDensity_normal_identifiable {p : V} (hp : p ∈ domain)
    (he : ∀ x : ℝ, logDensity x p = logDensity x 0) : p = 0 := by
  have hfun : (fun x ↦ logDensity x p) = fun x ↦ logDensity x (0 : V) := funext he
  have hD (x : ℝ) : observationScore x p = -x := by
    rw [← (observationScore_deriv x hp).deriv, hfun,
      (observationScore_deriv x truth_mem).deriv]
    simp [observationScore]
  have hloc : p 0 = 0 := by
    have h := hD (p 0)
    simp [observationScore] at h
    linarith
  let a := Real.exp (-p 1)^2
  have ha : 0 < a := sq_pos_of_pos (Real.exp_pos _)
  have h1 := hD 1
  have h2 := hD 2
  simp only [observationScore, hloc, sub_zero, one_mul, mul_pow, one_pow] at h1 h2
  have h1' : -(1+p 2)*a/(1+p 2*a) = -1 := by
    convert h1 using 1 <;> ring
  have h2' : -(1+p 2)*2*a/(1+p 2*(4*a)) = -2 := by
    convert h2 using 1 <;> ring
  have hden1 : 0 < 1+p 2*a := by linarith [mul_nonneg hp.1 ha.le]
  have hden2 : 0 < 1+p 2*(4*a) := by nlinarith [mul_nonneg hp.1 ha.le]
  have ha1 : a = 1 := by
    have h := (div_eq_iff hden1.ne').mp h1'
    linarith
  have ht : p 2 = 0 := by
    rw [ha1] at hden2 h2'
    have h := (div_eq_iff hden2.ne').mp h2'
    linarith
  have hs : p 1 = 0 := by
    have he : Real.exp (-(p 1)-p 1) = Real.exp 0 := by
      rw [Real.exp_zero, sub_eq_add_neg, Real.exp_add]
      simpa [a,pow_two] using ha1
    have h := Real.exp_injective he
    linarith
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact hloc
  · exact hs
  · exact ht

/-- Standardize the location and log scale by the true normal location and
scale. Inverse degrees of freedom is unchanged. -/
@[expose] noncomputable def standardizeParameter (m η : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![(p 0-m)*Real.exp (-η),p 1-η,p 2]

@[expose] noncomputable def standardizeObservation (m η x : ℝ) : ℝ :=
  (x-m)*Real.exp (-η)

@[expose] noncomputable def normalTruth (m η : ℝ) : V :=
  WithLp.toLp 2 ![m,η,0]

theorem standardize_truth (m η : ℝ) :
    standardizeParameter m η (normalTruth m η) = 0 := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> simp [standardizeParameter,normalTruth]

theorem standardize_domain (m η : ℝ) (p : V) :
    standardizeParameter m η p ∈ domain ↔ p ∈ domain := Iff.rfl

theorem logDensity_standardize (m η x : ℝ) (p : V) :
    logDensity x p = logDensity (standardizeObservation m η x) (standardizeParameter m η p) - η := by
  have hz : (standardizeObservation m η x-standardizeParameter m η p 0) *
      Real.exp (-standardizeParameter m η p 1) = (x-p 0)*Real.exp (-p 1) := by
    change ((x-m)*Real.exp (-η)-(p 0-m)*Real.exp (-η))*Real.exp (-(p 1-η)) = _
    rw [show -(p 1-η) = -p 1+η by ring, Real.exp_add,
      show (x-m)*Real.exp (-η)-(p 0-m)*Real.exp (-η) = (x-p 0)*Real.exp (-η) by ring]
    rw [mul_assoc, mul_left_comm (Real.exp (-η)), ← Real.exp_add, neg_add_cancel, Real.exp_zero, mul_one]
  unfold logDensity
  rw [hz]
  change (if p 2 = 0 then _ else _) = (if p 2 = 0 then _ else _) - η
  split <;> simp [standardizeParameter] <;> ring

noncomputable def normalLaw (m η : ℝ) : Measure ℝ :=
  gaussianReal m (Real.exp η ^ 2).toNNReal

theorem normalLaw_standardize (m η : ℝ) :
    (normalLaw m η).map (standardizeObservation m η) = gaussianReal 0 1 := by
  rw [normalLaw, show standardizeObservation m η =
    (fun x : ℝ ↦ x / Real.exp η) ∘ (fun x : ℝ ↦ x-m) by
      funext x; simp [standardizeObservation, Real.exp_neg, div_eq_mul_inv]]
  rw [← Measure.map_map (by fun_prop) (by fun_prop),
    gaussianReal_map_sub_const, sub_self, gaussianReal_map_div_const, zero_div]
  congr 1
  apply NNReal.eq
  simp [Real.coe_toNNReal _ (sq_nonneg (Real.exp η)),
    div_self (pow_ne_zero 2 (Real.exp_ne_zero _))]

noncomputable def normalJacobian (η : ℝ) : V →L[ℝ] V :=
  Real.exp (-η) • (innerSL ℝ (axis 0)).smulRight (axis 0) +
    (innerSL ℝ (axis 1)).smulRight (axis 1) +
    (innerSL ℝ (axis 2)).smulRight (axis 2)

theorem normalJacobian_inner (η : ℝ) (x y : V) :
    ⟪normalJacobian η x,y⟫ = Real.exp (-η)*x 0*y 0+x 1*y 1+x 2*y 2 := by
  simp [normalJacobian, inner_add_left, real_inner_smul_left, axis_inner]
  ring

theorem normalJacobian_symmetric (η : ℝ) (x y : V) :
    ⟪normalJacobian η x,y⟫ = ⟪x,normalJacobian η y⟫ := by
  rw [real_inner_comm (normalJacobian η y) x, normalJacobian_inner, normalJacobian_inner]
  ring

theorem standardizeParameter_linear (m η : ℝ) (p : V) :
    standardizeParameter m η p = normalJacobian η (p-normalTruth m η) := by
  apply ext_inner_right ℝ
  intro y
  rw [normalJacobian_inner]
  simp [PiLp.inner_apply, Real.inner_apply, Fin.sum_univ_three,standardizeParameter,normalTruth]
  ring

theorem standardizeParameter_hasFDeriv (m η : ℝ) (p : V) :
    HasFDerivAt (standardizeParameter m η) (normalJacobian η) p := by
  rw [show standardizeParameter m η = fun p ↦ normalJacobian η (p-normalTruth m η)
    from funext (standardizeParameter_linear m η)]
  have h := (normalJacobian η).hasFDerivAt.comp p
    ((hasFDerivAt_id p).sub_const (normalTruth m η))
  change HasFDerivAt (fun p ↦ normalJacobian η (p-normalTruth m η)) (normalJacobian η) p
  convert h using 1 <;> first | rfl | simp

noncomputable def scoreAtNormal (m η x : ℝ) : V :=
  normalJacobian η (score (standardizeObservation m η x))

noncomputable def informationAtNormal (η : ℝ) : V →L[ℝ] V :=
  (normalJacobian η).comp (information.comp (normalJacobian η))

theorem logDensity_hasFDerivWithin_normal (m η x : ℝ) :
    HasFDerivWithinAt (logDensity x) (innerSL ℝ (scoreAtNormal m η x))
      domain (normalTruth m η) := by
  let p := normalTruth m η
  let z := standardizeObservation m η x
  have h₁ : HasFDerivWithinAt (logDensity z) (innerSL ℝ (score z))
      domain (standardizeParameter m η p) := by
    rw [standardize_truth]; exact logDensity_hasFDerivWithin z
  have h₂ : MapsTo (standardizeParameter m η) domain domain :=
    fun p hp ↦ (standardize_domain m η p).mpr hp
  have h := (h₁.comp p (standardizeParameter_hasFDeriv m η p).hasFDerivWithinAt h₂).sub_const η
  have he : (fun q ↦ logDensity z (standardizeParameter m η q)-η) = logDensity x :=
    funext fun q ↦ (logDensity_standardize m η x q).symm
  have h' : HasFDerivWithinAt (logDensity x) ((innerSL ℝ (score z)).comp (normalJacobian η))
      domain p := by
    rw [← he]
    exact h
  convert h' using 1
  ext v
  simp only [scoreAtNormal, ContinuousLinearMap.comp_apply, innerSL_apply_apply]
  exact normalJacobian_symmetric η _ _

theorem projection_variance_normal (m η : ℝ) (v : V) :
    Var[fun x ↦ ⟪scoreAtNormal m η x,v⟫; normalLaw m η] =
      ⟪informationAtNormal η v,v⟫ := by
  simp only [scoreAtNormal, informationAtNormal, ContinuousLinearMap.comp_apply,
    normalJacobian_symmetric]
  have h : HasLaw (standardizeObservation m η) (gaussianReal 0 1) (normalLaw m η) :=
    ⟨(by unfold standardizeObservation; fun_prop), normalLaw_standardize m η⟩
  have hm : Measurable (fun x : ℝ ↦ ⟪score x,normalJacobian η v⟫) :=
    (score_continuous.inner continuous_const).measurable
  change Var[(fun x ↦ ⟪score x,normalJacobian η v⟫) ∘ standardizeObservation m η; normalLaw m η] = _
  rw [← covariance_self (hm.comp_aemeasurable h.aemeasurable),
    h.covariance_comp hm.aemeasurable hm.aemeasurable, covariance_self hm.aemeasurable,
    projection_variance]

theorem logQuot_bounds {t : ℝ} (ht : 0 ≤ t) :
    0 ≤ Binet.logQuot t ∧ Binet.logQuot t ≤ 1 := by
  rcases ht.eq_or_lt with h | h
  · simp [← h,Binet.logQuot_zero]
  rw [Binet.logQuot_formula h.ne']
  refine ⟨div_nonneg (Real.log_nonneg (by linarith)) h.le, ?_⟩
  apply (div_le_one h).mpr
  have hh := Real.log_le_sub_one_of_pos (show 0 < 1+t by linarith)
  linarith

/-- The common Cauchy-like upper bound needed to exclude scale and
location escapes in the full lst closure. -/
theorem kernel_tail_upper (z : ℝ) {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) :
    -(1+t)*z^2*Binet.logQuot (t*z^2)/2 ≤ -Real.log (1+z^2/2) := by
  by_cases hz : z = 0
  · simp [hz]
  rcases ht.1.eq_or_lt with ht0 | ht0
  · rw [← ht0]
    simp only [zero_add, one_mul, zero_mul, Binet.logQuot_zero, mul_one]
    have hh := Real.log_le_sub_one_of_pos (show 0 < 1+z^2/2 by positivity)
    linarith
  rw [Binet.logQuot_formula (mul_ne_zero ht0.ne' (pow_ne_zero 2 hz))]
  have he : -(1+t)*z^2*(Real.log (1+t*z^2)/(t*z^2))/2 =
      -((1+t)/(2*t))*Real.log (1+t*z^2) := by field_simp
  rw [he, neg_mul, neg_le_neg_iff]
  have hk : 0 ≤ Real.log (1+t*z^2) := Real.log_nonneg (by nlinarith [mul_nonneg ht0.le (sq_nonneg z)])
  by_cases hsmall : t ≤ 1/2
  · have hc := strictConcaveOn_log_Ioi.concaveOn.2
      (show (1 : ℝ) ∈ Ioi 0 by norm_num)
      (show (1+z^2/2 : ℝ) ∈ Ioi 0 from show 0 < 1+z^2/2 by positivity)
      (show 0 ≤ 1-2*t by linarith) (show 0 ≤ 2*t by positivity)
      (show (1-2*t)+2*t = 1 by ring)
    simp only [smul_eq_mul, Real.log_one, mul_zero, zero_add] at hc
    rw [show (1-2*t)*1+2*t*(1+z^2/2) = 1+t*z^2 by ring] at hc
    have h₁ : Real.log (1+z^2/2) ≤ Real.log (1+t*z^2)/(2*t) := by
      apply (le_div_iff₀ (by positivity : 0 < 2*t)).mpr
      linarith
    refine h₁.trans ?_
    rw [div_mul_eq_mul_div]
    apply (div_le_div_iff_of_pos_right (by positivity : 0 < 2*t)).mpr
    nlinarith [mul_nonneg ht0.le hk]
  · have h₁ : Real.log (1+z^2/2) ≤ Real.log (1+t*z^2) := by
      apply Real.log_le_log (by positivity)
      nlinarith [mul_nonneg (sub_nonneg.mpr (le_of_lt (lt_of_not_ge hsmall))) (sq_nonneg z)]
    refine h₁.trans ?_
    have hcoef : 1 ≤ (1+t)/(2*t) := by
      apply (le_div_iff₀ (by positivity : 0 < 2*t)).mpr
      linarith [ht.2]
    exact le_mul_of_one_le_left hk hcoef

/-- Uniform integrable polynomial envelope on a bounded location/log-scale
box, including all inverse-df values in the closed lst domain. -/
theorem compact_logDensity_envelope (R : ℝ) (hR : 0 ≤ R) :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ (x : ℝ) (p : V), p ∈ domain → ‖p‖ ≤ R →
      |logDensity x p| ≤ C*(1+x^2) := by
  have hc : ContinuousOn Binet.tRatioExt (Icc (0 : ℝ) 1) := fun t ht ↦
    (Binet.tRatioExt_hasDeriv (by linarith [ht.1] : -1 < t)).continuousAt.continuousWithinAt
  obtain ⟨M,hM⟩ := (isCompact_Icc.image_of_continuousOn hc).isBounded.exists_norm_le
  let K := 2*(1+R^2)*Real.exp (2*R)
  let D := R+|Real.log (2*Real.pi)/2|+|M|
  refine ⟨D+K, by dsimp [D,K]; positivity, fun x p hp hnorm ↦ ?_⟩
  have hm : |p 0| ≤ R := (PiLp.norm_apply_le p 0).trans hnorm
  have hs : |p 1| ≤ R := (PiLp.norm_apply_le p 1).trans hnorm
  have ht : p 2 ∈ Icc (0 : ℝ) 1 := hp
  have hratio : |Binet.tRatioExt (p 2)| ≤ |M| :=
    (hM _ ⟨p 2,ht,rfl⟩).trans (le_abs_self _)
  let z := (x-p 0)*Real.exp (-p 1)
  have hzsq : z^2 ≤ K*(1+x^2) := by
    have he' : Real.exp (-p 1)^2 ≤ Real.exp (2*R) := by
      rw [pow_two, ← Real.exp_add]
      exact Real.exp_le_exp.mpr (by linarith [(abs_le.mp hs).1])
    have hloc : (x-p 0)^2 ≤ 2*(x^2+R^2) := by
      have hp0 : (p 0)^2 ≤ R^2 := by nlinarith [(abs_le.mp hm).1,(abs_le.mp hm).2]
      nlinarith [sq_nonneg (x+p 0)]
    dsimp [z,K]
    rw [mul_pow]
    calc
      _ ≤ 2*(x^2+R^2)*Real.exp (2*R) :=
        mul_le_mul hloc he' (sq_nonneg _) (by positivity)
      _ ≤ _ := by
        nlinarith [mul_nonneg (mul_nonneg (sq_nonneg R) (sq_nonneg x)) (Real.exp_pos (2*R)).le]
  have hq := logQuot_bounds (mul_nonneg ht.1 (sq_nonneg z))
  have hkernel : |(1+p 2)*z^2*Binet.logQuot (p 2*z^2)/2| ≤ z^2 := by
    rw [abs_of_nonneg (by positivity [ht.1,hq.1])]
    have h₁ := mul_le_mul_of_nonneg_left hq.2 (mul_nonneg (by linarith [ht.1]) (sq_nonneg z))
    nlinarith [mul_le_mul_of_nonneg_right ht.2 (sq_nonneg z)]
  rw [← logDensityExt_eq x hp]
  change |-p 1-Real.log (2*Real.pi)/2+Binet.tRatioExt (p 2)-
    (1+p 2)*z^2*Binet.logQuot (p 2*z^2)/2| ≤ _
  calc
    _ ≤ |-p 1-Real.log (2*Real.pi)/2+Binet.tRatioExt (p 2)|+
      |(1+p 2)*z^2*Binet.logQuot (p 2*z^2)/2| := abs_sub _ _
    _ ≤ (|-p 1-Real.log (2*Real.pi)/2|+|Binet.tRatioExt (p 2)|)+
      |(1+p 2)*z^2*Binet.logQuot (p 2*z^2)/2| := add_le_add_left (abs_add_le _ _) _
    _ ≤ (|p 1|+|Real.log (2*Real.pi)/2|+|Binet.tRatioExt (p 2)|)+
      |(1+p 2)*z^2*Binet.logQuot (p 2*z^2)/2| := by
        simpa only [abs_neg] using add_le_add_left (add_le_add_left (abs_sub (-p 1) _) _) _
    _ ≤ D+K*(1+x^2) := by dsimp [D]; linarith [hkernel.trans hzsq]
    _ ≤ (D+K)*(1+x^2) := by
      have hD : 0 ≤ D := by dsimp [D]; positivity
      nlinarith [mul_nonneg hD (sq_nonneg x)]

theorem domain_closed : IsClosed domain := by
  have h := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) (2 : Fin 3)
  exact (isClosed_le continuous_const h).inter (isClosed_le h continuous_const)

theorem compact_uniform_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (R : ℝ) (hR : 0 ≤ R) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop,
      ∀ p : V, p ∈ domain → ‖p‖ ≤ R →
        |empiricalMean sample (fun x ↦ logDensity x p) n ω -
          (∫ x, logDensity x p ∂gaussianReal 0 1)| < ε := by
  let K : Set V := domain ∩ Metric.closedBall 0 R
  have hK : IsCompact K := (isCompact_closedBall (0 : V) R).of_isClosed_subset
    (domain_closed.inter Metric.isClosed_closedBall) inter_subset_right
  letI : CompactSpace K := isCompact_iff_compactSpace.mp hK
  letI : Nonempty K := ⟨⟨0, truth_mem, Metric.mem_closedBall_self hR⟩⟩
  obtain ⟨C,_,hbound⟩ := compact_logDensity_envelope R hR
  let f (x : ℝ) (p : K) := logDensity x p
  have hc (x : ℝ) : Continuous (f x) :=
    (logDensity_continuousOn x).comp_continuous continuous_subtype_val (fun p ↦ p.2.1)
  have hm (p : K) : Measurable (fun x ↦ f x p) :=
    logDensity_measurable.comp (measurable_id.prodMk measurable_const)
  have hi : Integrable (fun x : ℝ ↦ C*(1+x^2)) (gaussianReal 0 1) :=
    ((integrable_const 1).add (gaussian_power_integrable 2)).const_mul C
  have hB (x : ℝ) (p : K) : ‖f x p‖ ≤ C*(1+x^2) :=
    hbound x p p.2.1 (by simpa [Metric.mem_closedBall, dist_zero_right] using p.2.2)
  have h := sample.uniform_strong_law hc hm hi hB
  filter_upwards [h] with ω hω
  intro ε hε
  filter_upwards [hω ε hε] with n hn p hp hnorm
  exact hn ⟨p,hp,by simpa [Metric.mem_closedBall, dist_zero_right] using hnorm⟩

/-- What is still needed globally: localization in a deterministic compact
set and a separated population maximizer. The compact uniform law supplies
the stochastic part of Wald's comparison. -/
theorem consistent_of_localization_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (R : ℝ) (hR : 0 ≤ R)
    (hloc : Tendsto (fun n ↦ P {ω | R < ‖m.estimate n ω‖}) atTop (𝓝 0))
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂gaussianReal 0 1)+δ ≤ (∫ x, logDensity x 0 ∂gaussianReal 0 1)) :
    Consistent P m.estimate 0 := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨δ,hδ,hgap⟩ := hgap ε hε
  let pop (p : V) := ∫ x, logDensity x p ∂gaussianReal 0 1
  let emp (n : ℕ) (ω : Ω) (p : V) := empiricalMean sample (fun x ↦ logDensity x p) n ω
  have hpop : Measurable pop :=
    logDensity_measurable.stronglyMeasurable.integral_prod_left'.measurable
  have hemp (n : ℕ) (f : Ω → V) (hf : AEMeasurable f P) :
      AEMeasurable (fun ω ↦ emp n ω (f ω)) P := by
    unfold emp empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ logDensity_measurable.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk hf)).const_smul (n : ℝ)⁻¹
  let K := domain ∩ Metric.closedBall (0 : V) R
  have hK : MeasurableSet K := (domain_closed.inter Metric.isClosed_closedBall).measurableSet
  let G (n : ℕ) : Set Ω := {ω | |emp n ω 0-pop 0| < δ/3 ∧
    (m.estimate n ω ∉ K ∨ |emp n ω (m.estimate n ω)-pop (m.estimate n ω)| < δ/3)}
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    change NullMeasurableSet ({ω | |emp n ω 0-pop 0| < δ/3} ∩
      ((m.estimate n ⁻¹' K)ᶜ ∪ {ω |
        |emp n ω (m.estimate n ω)-pop (m.estimate n ω)| < δ/3})) P
    exact (nullMeasurableSet_lt (continuous_abs.measurable.comp_aemeasurable ((hemp n (fun _ ↦ (0 : V)) aemeasurable_const).sub_const (pop 0))) aemeasurable_const).inter
      (((hK.preimage (m.measurable_estimate n)).compl.nullMeasurableSet).union
        (nullMeasurableSet_lt (continuous_abs.measurable.comp_aemeasurable ((hemp n _ (m.measurable_estimate n).aemeasurable).sub
          (hpop.comp (m.measurable_estimate n)).aemeasurable)) aemeasurable_const))
  have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [compact_uniform_law sample R hR] with ω hω
    filter_upwards [hω (δ/3) (by positivity)] with n hn
    refine ⟨hn 0 truth_mem (by simpa), ?_⟩
    by_cases hk : m.estimate n ω ∈ K
    · exact Or.inr (hn _ hk.1 (by simpa [Metric.mem_closedBall,dist_zero_right] using hk.2))
    · exact Or.inl hk
  have hb := tendsto_measure_compl_of_ae_eventually (P := P)
    (G := fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
    (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) (by
      have hEq : ∀ᵐ ω ∂P, ∀ n, (ω ∈ toMeasurable P (G n)ᶜ) ↔ ω ∈ (G n)ᶜ :=
        ae_all_iff.mpr fun n ↦ (hG n).compl.toMeasurable_ae_eq
      filter_upwards [hev,hEq] with ω hh heq
      filter_upwards [hh] with n hn
      exact fun hbad ↦ (heq n).mp hbad hn)
  change Tendsto (fun n ↦ P (toMeasurable P (G n)ᶜ)ᶜᶜ) atTop (𝓝 0) at hb
  simp only [compl_compl, measure_toMeasurable] at hb
  let F (n : ℕ) := {ω | ¬ (m.estimate n ω ∈ domain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}
  let E (n : ℕ) := {ω | R < ‖m.estimate n ω‖}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hmax
  have hE : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := hloc
  change Tendsto (fun n ↦ P {ω | ε ≤ ‖m.estimate n ω - (0 : V)‖}) atTop (𝓝 0)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hb.add hE).add hF) (Eventually.of_forall fun _ ↦ zero_le)
  refine Eventually.of_forall fun n ↦ ?_
  refine (measure_mono (t := (G n)ᶜ ∪ E n ∪ F n) ?_).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro ω hω
  by_contra hbad
  simp only [mem_union, mem_compl_iff, mem_ofPred_eq, not_or, not_not, not_lt] at hbad
  obtain ⟨⟨hg,hR'⟩,hfit⟩ := hbad
  have hR'' : ‖m.estimate n ω‖ ≤ R := not_lt.mp hR'
  have hfit' : m.estimate n ω ∈ domain ∧ IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω) := not_not.mp hfit
  let p := m.estimate n ω
  have hpK : p ∈ K := ⟨hfit'.1,by simpa [Metric.mem_closedBall,dist_zero_right] using hR''⟩
  have hg' := hg.2.resolve_left (by simpa [p] using hpK)
  have hpopgap := hgap p hfit'.1 hR'' (by simpa [p] using hω)
  have hmax' : emp n ω 0 ≤ emp n ω p := by
    have h := hfit'.2 truth_mem
    exact mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n : ℝ)⁻¹)
  change pop p+δ ≤ pop 0 at hpopgap
  have h₁ := (abs_lt.mp hg.1).1
  have h₂ := (abs_lt.mp hg').2
  linarith

/-- The remaining statistical hypotheses can be split into global
localization, population separation, and the two local expansion scales. -/
theorem mle_normal_face_of_localization_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (R : ℝ) (hR : 0 ≤ R)
    (hloc : Tendsto (fun n ↦ P {ω | R < ‖m.estimate n ω‖}) atTop (𝓝 0))
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂gaussianReal 0 1)+δ ≤ (∫ x, logDensity x 0 ∂gaussianReal 0 1))
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature) :
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw := by
  have hc := consistent_of_localization_gap sample m hmax R hR hloc hgap
  exact ⟨hc,mle_normal_face sample hexp hrel m hmax hc⟩

end Asymptotics.Face.StudentT
