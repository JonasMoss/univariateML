module

public import Asymptotics.Families.StudentHeld
import all Asymptotics.Families.StudentHeavy
import all Asymptotics.Face.StudentTUnconditional
public import Asymptotics.Families.StudentHeavyConsistency
public import Asymptotics.Basic.DominatedScore
import all Asymptotics.Families.StudentRegular
import all Asymptotics.Families.StudentCommon
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Student local derivative data at arbitrary positive degrees of freedom -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.StudentSmallDf

open Asymptotics.StudentCommon
open Asymptotics.StudentHeavy (scoreCoord_bound_log)

open Real
open Asymptotics.Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)


def posDomain : Set V := {p | 0 < p 2}
theorem posDomain_open : IsOpen posDomain :=
  isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)

def parameter (p : V) (hp : p ∈ posDomain) : InteriorPoint V :=
  ⟨posDomain,posDomain_open,p,hp⟩

theorem density_integral {p : V} (hp : 0 ≤ p 2) :
    (∫ x, Real.exp (logDensity x p)) = 1 := by
  let f (x : ℝ) := Real.exp (logDensity x (Face.StudentT.shapeParam (p 2)))
  have hparam : Face.StudentT.standardizeParameter (p 0) (p 1) p = Face.StudentT.shapeParam (p 2) := by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i <;> simp [Face.StudentT.standardizeParameter,Face.StudentT.shapeParam]
  have he (x : ℝ) : Real.exp (logDensity x p) =
      Real.exp (-p 1)*f ((x-p 0)*Real.exp (-p 1)) := by
    rw [Face.StudentT.logDensity_standardize (p 0) (p 1) x p,hparam,Real.exp_sub,Real.exp_neg]
    change f ((x-p 0)*Real.exp (-p 1)) / Real.exp (p 1) = _
    rw [Real.exp_neg]
    ring
  simp_rw [he]
  rw [integral_const_mul]
  have hshift : (∫ x, f ((x-p 0)*Real.exp (-p 1))) =
      ∫ x, f (x*Real.exp (-p 1)) := by
    simpa only [sub_eq_add_neg] using
      (integral_add_right_eq_self (μ := volume) (fun x ↦ f (x*Real.exp (-p 1))) (-p 0))
  rw [hshift,Measure.integral_comp_mul_right]
  simp only [smul_eq_mul,abs_of_pos (inv_pos.mpr (Real.exp_pos _))]
  have hh : (∫ x, f x) = 1 := Face.StudentT.shape_density_integral hp
  rw [hh,mul_one,mul_inv_cancel₀ (Real.exp_pos _).ne']


theorem density_integrable {p : V} (hp : 0 ≤ p 2) : Integrable (density p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem law_isProbabilityMeasure {p : V} (hp : 0 ≤ p 2) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (exp_pos _).le)]
  exact congrArg ENNReal.ofReal (density_integral hp) |>.trans ENNReal.ofReal_one

theorem compact_density_envelope {K : Set V} (hK : IsCompact K)
    (hdom : K ⊆ posDomain) :
    ∃ a > (1/2:ℝ), ∃ C > (0:ℝ), ∀ x q, q ∈ K →
      density q x ≤ C*(1+x^2)^(-a) := by
  by_cases hKN : K.Nonempty
  · have hpos (q : V) (hq : q ∈ K) : 0 < q 2 := (hdom hq)
    obtain ⟨R,hR,M,hM,hB⟩ := compact_parameter_bounds hK hpos
    obtain ⟨q₀,hq₀,hmax⟩ := hK.exists_isMaxOn hKN
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousOn
    let T := q₀ 2
    have hT : 0 < T := hpos q₀ hq₀
    let a := (T⁻¹+1)/2
    have ha : 1/2 < a := by dsimp [a]; linarith [inv_pos.mpr hT]
    let J := 1+2*R^2+2*M*exp (2*R)
    have hJ : 1 ≤ J := by dsimp [J]; nlinarith [mul_nonneg (show 0 ≤ M by linarith) (exp_pos (2*R)).le]
    have hJp : 0 < J := zero_lt_one.trans_le hJ
    have hpeakC : ContinuousOn (fun q : V ↦ exp (normalizer (q 2)-q 1)) K := by
      intro q hq
      exact (((analytic_normalizer (hpos q hq)).continuousAt.comp'
        (f := fun q : V ↦ q 2) (PiLp.continuous_apply 2 _ 2).continuousAt).sub
        (PiLp.continuous_apply 2 _ 1).continuousAt).rexp.continuousWithinAt
    obtain ⟨B,hB'⟩ := (hK.image_of_continuousOn hpeakC).isBounded.exists_norm_le
    let C := (|B|+1)*J^a
    refine ⟨a,ha,C,by dsimp [C]; positivity,fun x q hq ↦ ?_⟩
    obtain ⟨hn,hqt,hqi,hqe,hqn⟩ := hB q hq
    have hq0 : |q 0| ≤ R := (PiLp.norm_apply_le q 0).trans hn
    have hq1 : |q 1| ≤ R := (PiLp.norm_apply_le q 1).trans hn
    have ht := hpos q hq
    have htT : q 2 ≤ T := hmax hq
    let D := denominator x q
    have hD : 0 < D := denominator_pos x ht
    have hD1 : 1 ≤ D := by dsimp [D,denominator]; nlinarith [mul_nonneg ht.le (sq_nonneg (residual x q))]
    have hscale : (x-q 0)^2 ≤ M*exp (2*R)*D := by
      have hqscale : 1 ≤ M*q 2 := by
        have hh := mul_le_mul_of_nonneg_right hqi ht.le
        rwa [inv_mul_cancel₀ ht.ne'] at hh
      have he : 1 ≤ exp (2*R)*exp (-q 1)^2 := by
        rw [pow_two,← exp_add,← exp_add,← exp_zero]
        apply exp_le_exp.mpr
        linarith only [(abs_le.mp hq1).2]
      have hprod := one_le_mul_of_one_le_of_one_le hqscale he
      have hh := mul_le_mul_of_nonneg_right hprod (sq_nonneg (x-q 0))
      have hD' : q 2*exp (-q 1)^2*(x-q 0)^2 ≤ D := by
        dsimp [D,denominator,StudentCommon.residual]
        ring_nf
        linarith
      have hp' := mul_le_mul_of_nonneg_left hD' (show 0 ≤ M*exp (2*R) by positivity)
      nlinarith only [hh,hp']
    have hq02 : (q 0)^2 ≤ R^2 := by
      simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg (q 0)) hq0 2
    have hx : 1+x^2 ≤ J*D := by
      have hx2 : x^2 ≤ 2*((x-q 0)^2+(q 0)^2) := by nlinarith only [sq_nonneg (x-2*q 0)]
      have h1 := mul_le_mul_of_nonneg_left hD1 (show 0 ≤ 1+2*R^2 by positivity)
      dsimp [J]
      nlinarith only [hx2,hq02,hscale,h1]
    have hpow : D^(-((q 2)⁻¹+1)/2) ≤ J^a*(1+x^2)^(-a) := by
      have hainv : T⁻¹ ≤ (q 2)⁻¹ := (inv_le_inv₀ hT ht).2 htT
      have ha' : a ≤ ((q 2)⁻¹+1)/2 := by dsimp [a]; linarith
      have hfirst : D^(-((q 2)⁻¹+1)/2) ≤ D^(-a) :=
        rpow_le_rpow_of_exponent_le hD1 (by linarith)
      have hquot : (1+x^2)/J ≤ D := (div_le_iff₀ hJp).2 (by linarith only [hx])
      have hsecond : D^(-a) ≤ ((1+x^2)/J)^(-a) :=
        rpow_le_rpow_of_nonpos (by positivity) hquot (by linarith)
      refine hfirst.trans (hsecond.trans_eq ?_)
      rw [div_rpow (by positivity : 0 ≤ 1+x^2) hJp.le, rpow_neg hJp.le,div_eq_mul_inv,inv_inv]
      ring
    have hform : density q x = density q (q 0)*D^(-((q 2)⁻¹+1)/2) := by
      rw [density_eq_kernel ht]
      simp only [sub_self,zero_pow (by decide : 2 ≠ 0),mul_zero,add_zero,one_rpow,mul_one]
      unfold D denominator StudentCommon.residual
      ring_nf
    have hpeak : density q (q 0) ≤ |B|+1 := by
      have hh := hB' _ ⟨q,hq,rfl⟩
      rw [Real.norm_of_nonneg (exp_pos _).le] at hh
      have he : density q (q 0) = exp (normalizer (q 2)-q 1) := by
        rw [density,← finiteLogDensity_eq _ ht]
        simp [finiteLogDensity,StudentCommon.residual,denominator]
      rw [he]
      linarith [le_abs_self B]
    rw [hform]
    dsimp [C]
    calc
      _ ≤ (|B|+1)*(J^a*(1+x^2)^(-a)) := mul_le_mul hpeak hpow
        (rpow_nonneg hD.le _) (by positivity)
      _ = _ := by ring
  · refine ⟨2,by norm_num,1,one_pos,fun x q hq ↦ ?_⟩
    exact (hKN ⟨q,hq⟩).elim


noncomputable def weight (b x : ℝ) := (1+x^2)^b

theorem weight_one {b : ℝ} (hb : 0 ≤ b) (x : ℝ) : 1 ≤ weight b x :=
  one_le_rpow (by linarith [sq_nonneg x] : 1 ≤ 1+x^2) hb

theorem weight_continuous (b : ℝ) : Continuous (weight b) := by
  have h : Continuous (fun x : ℝ ↦ 1+x^2) := continuous_const.add (continuous_id.pow 2)
  exact h.rpow_const (fun _ ↦ Or.inl (by positivity))

theorem weighted_kernel_integrable {a b : ℝ} (hab : 1/2 < a-b) :
    Integrable (fun x : ℝ ↦ weight b x*(1+x^2)^(-a)) := by
  apply (kernel_integrable_shift (m := 0) (t := 1) hab one_pos).congr
  filter_upwards [] with x
  simp only [sub_zero,one_mul,weight,← rpow_add (by positivity : 0 < 1+x^2)]
  congr 1
  ring

theorem weight_integrable_of_compact {K : Set V} {p : V}
    (hp : p ∈ K) {a C b : ℝ} (hC : 0 ≤ C) (hab : 1/2 < a-b)
    (hD : ∀ x q, q ∈ K → density q x ≤ C*(1+x^2)^(-a)) :
    Integrable (weight b) (law p) := by
  rw [integrable_law_iff]
  apply ((weighted_kernel_integrable hab).const_mul C).mono'
    ((measurable_density p).mul (weight_continuous b).measurable).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density p x * weight b x‖ ≤ C*(weight b x*(1+x^2)^(-a))
  rw [Real.norm_of_nonneg (show 0 ≤ density p x * weight b x from mul_nonneg (exp_pos _).le (rpow_nonneg (by positivity) _))]
  calc
    _ ≤ (C*(1+x^2)^(-a))*weight b x := mul_le_mul_of_nonneg_right (hD x p hp) (rpow_nonneg (by positivity) _)
    _ = _ := by ring


theorem compact_derivative_envelopes {K : Set V} (hK : IsCompact K)
    (hdom : K ⊆ posDomain) {b : ℝ} (hb : 0 < b) :
    ∃ C > (0:ℝ), ∀ x q, q ∈ K →
      ‖hessian x q‖ ≤ C*weight b x ∧ ‖gradient x q‖^2 ≤ C*weight b x := by
  have hpos (q : V) (hq : q ∈ K) : 0 < q 2 := hdom hq
  obtain ⟨R,hR,M,hM,hB⟩ := compact_parameter_bounds hK hpos
  have hN : ContinuousOn (fun q : V ↦ deriv normalizer (q 2)) K := by
    intro q hq
    exact ((analytic_normalizer (hpos q hq)).deriv.continuousAt.comp'
      (f := fun q : V ↦ q 2) (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt
  obtain ⟨N,hN'⟩ := (hK.image_of_continuousOn hN).isBounded.exists_norm_le
  let A := max M |N|
  have hA : 1 ≤ A := hM.trans (le_max_left _ _)
  let Z := 2*(1+R^2)*exp (2*R)
  let J := 1+A*Z
  let W := J^(b/2)/(b/2)
  have hJ : 0 < J := by dsimp [J,Z]; positivity
  have hW : 0 < W := by dsimp [W]; positivity
  let C₁ := 9*16*(A+1)^8*(1+W)
  let C₂ := 3*(4*(A+1)^5*(1+W))^2
  refine ⟨C₁+C₂,by dsimp [C₁,C₂]; positivity,?_⟩
  intro x q hq
  obtain ⟨hn,ht,htinv,he,hNN⟩ := hB q hq
  have hnorm : |deriv normalizer (q 2)| ≤ A := by
    have hh := hN' _ ⟨q,hq,rfl⟩
    rw [Real.norm_eq_abs] at hh
    exact hh.trans ((le_abs_self N).trans (le_max_right _ _))
  have hz := residual_sq_bound x q hR ((PiLp.norm_apply_le q 0).trans hn)
    ((PiLp.norm_apply_le q 1).trans hn)
  change (StudentCommon.residual x q)^2 ≤ Z*(1+x^2) at hz
  have hD : denominator x q ≤ J*(1+x^2) := by
    unfold denominator
    have hh := mul_le_mul (ht.trans (le_max_left _ _)) hz (sq_nonneg _) (by linarith : 0 ≤ A)
    dsimp [J]
    nlinarith only [hh,sq_nonneg x]
  have hD1 : 1 ≤ denominator x q := by unfold denominator; nlinarith [mul_nonneg (hpos q hq).le (sq_nonneg (StudentCommon.residual x q))]
  have hlog : |log (denominator x q)| ≤ W*weight (b/2) x := by
    rw [abs_of_nonneg (log_nonneg hD1)]
    refine (log_le_rpow_div (denominator_pos x (hpos q hq)).le (half_pos hb)).trans ?_
    have hh := rpow_le_rpow (denominator_pos x (hpos q hq)).le hD (half_pos hb).le
    calc
      _ ≤ (J*(1+x^2))^(b/2)/(b/2) := div_le_div_of_nonneg_right hh (half_pos hb).le
      _ = _ := by rw [mul_rpow hJ.le (by positivity)]; unfold W weight; ring
  have hWt : 1 ≤ weight (b/2) x := weight_one (half_pos hb).le x
  have hWb : 1 ≤ weight b x := weight_one hb.le x
  have hWle : weight (b/2) x ≤ weight b x :=
    rpow_le_rpow_of_exponent_le (by linarith [sq_nonneg x]) (by linarith)
  have hWsq : (weight (b/2) x)^2 = weight b x := by
    unfold weight
    rw [pow_two,← rpow_add (by positivity)]
    congr 1
    ring
  have hK1 : 1+W*weight (b/2) x ≤ (1+W)*weight (b/2) x := by linarith
  have hLog1 : |log (denominator x q)| ≤ (A+1)*(W*weight (b/2) x) := by
    exact hlog.trans (le_mul_of_one_le_left (by positivity) (by linarith))
  have hLog2 : |log (denominator x q)| ≤ 2*(A+1)*(W*weight (b/2) x) := by
    exact hlog.trans (le_mul_of_one_le_left (by positivity) (by linarith))
  have hess (i j : Fin 3) := hessEntry_bound_log x (hpos q hq) hA
    (ht.trans (le_max_left _ _)) (htinv.trans (le_max_left _ _)) (he.trans (le_max_left _ _))
    (hNN.trans (le_max_left _ _)) (by positivity : 0 ≤ W*weight (b/2) x) hLog1 i j
  have hCb : 0 ≤ C₁ := by dsimp [C₁]; positivity
  have hCc : 0 ≤ C₂ := by dsimp [C₂]; positivity
  constructor
  · refine (norm_hessian_le x q (by positivity) hess).trans ?_
    have hbound : 1+W*weight (b/2) x ≤ (1+W)*weight b x :=
      hK1.trans (mul_le_mul_of_nonneg_left hWle (by positivity))
    have hh := mul_le_mul_of_nonneg_left hbound (show 0 ≤ 9*16*(A+1)^8 by positivity)
    dsimp [C₁]
    nlinarith only [hh,mul_nonneg hCc (show 0 ≤ weight b x by positivity)]
  · have hs (i : Fin 3) : (scoreCoord x q i)^2 ≤ (4*(A+1)^5*(1+W))^2*weight b x := by
      have hh := scoreCoord_bound_log x (hpos q hq) hA
        (ht.trans (le_max_left _ _)) (htinv.trans (le_max_left _ _))
        (he.trans (le_max_left _ _)) hnorm (by positivity : 0 ≤ W*weight (b/2) x) hLog2 i
      have hh' := hh.trans (mul_le_mul_of_nonneg_left hK1 (show 0 ≤ 4*(A+1)^5 by positivity))
      calc
        _ = |scoreCoord x q i|^2 := (sq_abs _).symm
        _ ≤ (4*(A+1)^5*((1+W)*weight (b/2) x))^2 := pow_le_pow_left₀ (abs_nonneg _) hh' 2
        _ = _ := by rw [← mul_assoc,mul_pow,hWsq]
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    simp only [gradient,Real.norm_eq_abs,sq_abs]
    dsimp [C₂]
    nlinarith only [hs 0,hs 1,hs 2,mul_nonneg hCb (show 0 ≤ weight b x by positivity)]

/-- A single compact ball, with a sufficiently small positive tail
power, supplies the integrable score and Hessian envelopes. -/
theorem local_envelopes {p : V} (hp : p ∈ posDomain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ posDomain ∧
      ∃ a b C B : ℝ, 0 < b ∧ 1/2 < a-b ∧ 0 < C ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density q x ≤ C*(1+x^2)^(-a)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B*weight b x ∧ ‖gradient x q‖^2 ≤ B*weight b x) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (posDomain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ posDomain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hsub
  let b := (a-1/2)/2
  have hb : 0 < b := by dsimp [b]; linarith
  obtain ⟨B,hB,hE⟩ := compact_derivative_envelopes hK hsub hb
  exact ⟨r/2,half_pos hr,hsub,a,b,C,B,hb,by dsimp [b]; linarith,hC,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ posDomain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity gradient hessian) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  letI := law_isProbabilityMeasure hp.le
  refine ⟨⟨r,hr,hball,fun x q hq ↦ hasFDerivAt_logDensity x (hball hq),
    fun x q hq ↦ hasFDerivAt_gradient x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q hq ↦ hessian_measurable (hball hq),
    fun x ↦ B*weight b x,?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  exact (weight_integrable_of_compact (Metric.mem_closedBall_self hr.le) hC.le hab hD).const_mul B

theorem scoreIdentities {p : V} (hp : p ∈ posDomain) :
    ScoreIdentities (law p) (fun x ↦ gradient x p) (fun x ↦ hessian x p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  exact scoreIdentities_of_weight (Metric.closedBall_mem_nhds p hr) (fun _ hq ↦ hball hq)
    (fun _ hq ↦ density_integral (hball hq).le) hC (weight_one hb.le)
    (weighted_kernel_integrable hab) hD (fun x q hq ↦ (hE x q hq).2) (fun x q hq ↦ (hE x q hq).1)

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ posDomain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) :=
  (scoreIdentities hp).coord_sq i

theorem scoreCoord_memLp {p : V} (hp : p ∈ posDomain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem centered_score {p : V} (hp : p ∈ posDomain) :
    (∫ x, gradient x p ∂law p) = 0 :=
  (scoreIdentities hp).centered

theorem rankOne_integrable {p : V} (hp : p ∈ posDomain) :
    Integrable (fun x ↦ rankOne x p) (law p) :=
  (scoreIdentities hp).outer

theorem hessian_integrable {p : V} (hp : p ∈ posDomain) :
    Integrable (fun x ↦ hessian x p) (law p) :=
  (scoreIdentities hp).hessian

theorem gradient_integrable {p : V} (hp : p ∈ posDomain) :
    Integrable (fun x ↦ gradient x p) (law p) :=
  (scoreIdentities hp).integrable

theorem mean_hessian_rankOne {p : V} (hp : p ∈ posDomain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) :=
  (scoreIdentities hp).mean

theorem score_projection_memLp {p : V} (hp : p ∈ posDomain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ posDomain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ posDomain) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (Face.StudentT.coordCLM i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa only [coord_apply,gradient] using h

theorem score_variance {p : V} (hp : p ∈ posDomain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := law_isProbabilityMeasure hp.le
  exact scoreCovariance_variance (score_projection_memLp hp) v

theorem information_posDef {p : V} (hp : p ∈ posDomain) :
    (information p).PosDef := by
  let := law_isProbabilityMeasure hp.le
  refine (ScoreMoments.of_projections (gradient_measurable hp) (score_projection_memLp hp)
    (score_projection_mean hp) fun v h0 ↦ ?_).posDef
  have hae : (fun y ↦ ⟪gradient y p,v⟫_ℝ) =ᵐ[law p] fun _ ↦ ∫ y, ⟪gradient y p,v⟫_ℝ ∂law p := by
    rw [score_projection_mean hp v]; exact h0
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact gradient_independent hp (congrFun he)

theorem scoreMoments {p : V} (hp : p ∈ posDomain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ posDomain) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := law_isProbabilityMeasure hp.le
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ posDomain) :
    (∫ x, rankOne x p ∂law p) = op (information p) :=
  (scoreIdentities hp).matrix (information_entry hp)

theorem mean_hessian {p : V} (hp : p ∈ posDomain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

end Asymptotics.StudentSmallDf
