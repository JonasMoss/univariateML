module

public import Asymptotics.Families.GB2LocalDerivatives
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ParetoClanThreshold

local notation "V" => GB2.Parameter

/-- Threshold score in the truth log-excess coordinate. -/
noncomputable def score (y : ℝ) (p : V) : ℝ :=
  (1-GB2.obsDerivative y p)*exp (-y)

/-- Negative observation curvature of the log-excess density. -/
noncomputable def k (y : ℝ) (p : V) :=
  p 0^2*(p 1+p 2)*sigmoid (p 0*(y-log (p 3)))*
    (1-sigmoid (p 0*(y-log (p 3))))

/-- Threshold log-Hessian in the truth log-excess coordinate. -/
noncomputable def hessian (y : ℝ) (p : V) : ℝ :=
  (1-GB2.obsDerivative y p-k y p)*exp (-2*y)

theorem obsDerivative_deriv (y : ℝ) (p : V) :
    HasDerivAt (fun x ↦ GB2.obsDerivative x p) (-k y p) y := by
  have hz := ((hasDerivAt_id y).sub_const (log (p 3))).const_mul (p 0)
  have hu := (hasDerivAt_sigmoid (p 0*(y-log (p 3)))).comp y hz
  have H := ((hu.const_mul (p 1+p 2)).const_sub (p 1)).const_mul (p 0)
  convert H using 1
  · rfl
  · simp [k]
    ring

theorem score_continuous (p : V) : Continuous (fun y ↦ score y p) := by
  unfold score GB2.obsDerivative
  fun_prop

theorem hessian_continuous (p : V) : Continuous (fun y ↦ hessian y p) := by
  unfold hessian GB2.obsDerivative k
  fun_prop

theorem coefficient_bound {p : V} (hp : p∈GB2.domain) (y : ℝ) :
    |1-GB2.obsDerivative y p| ≤ 1+p 0*(p 1+p 2) := by
  let u := sigmoid (p 0*(y-log (p 3)))
  have hu : 0≤u := (sigmoid_pos _).le
  have hu' : u≤1 := (sigmoid_lt_one _).le
  have h : 0≤p 0*(p 1+p 2) := mul_nonneg hp.1.le (add_nonneg hp.2.1.le hp.2.2.1.le)
  have hA : 0≤p 0*(p 1+p 2)*u := mul_nonneg h hu
  have hB : p 0*(p 1+p 2)*u≤p 0*(p 1+p 2) := by
    simpa using mul_le_mul_of_nonneg_left hu' h
  unfold GB2.obsDerivative
  change |1-p 0*(p 1-(p 1+p 2)*u)|≤_
  apply abs_le.mpr
  constructor <;> nlinarith only [hA,hB,mul_nonneg hp.1.le hp.2.1.le,
    mul_nonneg hp.1.le hp.2.2.1.le]

theorem k_bound {p : V} (hp : p∈GB2.domain) (y : ℝ) :
    0≤k y p ∧ k y p≤p 0^2*(p 1+p 2) := by
  let u := sigmoid (p 0*(y-log (p 3)))
  have hu : 0≤u := (sigmoid_pos _).le
  have hu' : u≤1 := (sigmoid_lt_one _).le
  have h : 0≤p 0^2*(p 1+p 2) := mul_nonneg (sq_nonneg _) (add_nonneg hp.2.1.le hp.2.2.1.le)
  change 0≤p 0^2*(p 1+p 2)*u*(1-u) ∧
    p 0^2*(p 1+p 2)*u*(1-u)≤p 0^2*(p 1+p 2)
  refine ⟨mul_nonneg (mul_nonneg h hu) (sub_nonneg.mpr hu'),?_⟩
  calc
    _ ≤ p 0^2*(p 1+p 2)*u := by
      nth_rw 2 [← mul_one (p 0^2*(p 1+p 2)*u)]
      exact mul_le_mul_of_nonneg_left (by linarith) (mul_nonneg h hu)
    _ ≤ _ := by simpa using mul_le_mul_of_nonneg_left hu' h

theorem exp_integrable {p : V} (hp : p∈GB2.domain)
    {t : ℝ} (ht : -p 0*p 1<t) (ht' : t<p 0*p 2) :
    Integrable (fun y ↦ exp (t*y)) (GB2.law p) := by
  apply GB2LogLaw.integrable_exp (log (p 3)) hp.1 hp.2.1 hp.2.2.1
  · rw [← mul_pos_iff_of_pos_right hp.1]
    field_simp [hp.1.ne']
    linarith
  · rw [← mul_pos_iff_of_pos_right hp.1]
    field_simp [hp.1.ne']
    linarith

theorem score_integrable {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    Integrable (fun y ↦ score y p) (GB2.law p) := by
  let C := 1+p 0*(p 1+p 2)
  have hi := (exp_integrable hp (t:= -1) (by linarith)
    (by have := mul_pos hp.1 hp.2.2.1; linarith)).const_mul C
  apply hi.mono' (score_continuous p).aestronglyMeasurable
  filter_upwards [] with y
  rw [Real.norm_eq_abs,score,abs_mul,abs_of_pos (exp_pos _)]
  simpa [C] using mul_le_mul_of_nonneg_right (coefficient_bound hp y) (exp_pos (-y)).le

theorem score_sq_integrable {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    Integrable (fun y ↦ (score y p)^2) (GB2.law p) := by
  let C := 1+p 0*(p 1+p 2)
  have hi := (exp_integrable hp (t:= -2) (by linarith)
    (by have := mul_pos hp.1 hp.2.2.1; linarith)).const_mul (C^2)
  apply hi.mono' ((score_continuous p).pow 2).aestronglyMeasurable
  filter_upwards [] with y
  change ‖(score y p)^2‖ ≤ C^2*exp (-2*y)
  rw [Real.norm_of_nonneg (sq_nonneg _),score,mul_pow,← exp_nat_mul]
  have h := pow_le_pow_left₀ (abs_nonneg _) (coefficient_bound hp y) 2
  rw [sq_abs] at h
  simpa [C,show (2:ℝ)* -y = -2*y by ring] using
    mul_le_mul_of_nonneg_right h (exp_pos ((2:ℝ)* -y)).le

theorem hessian_integrable {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    Integrable (fun y ↦ hessian y p) (GB2.law p) := by
  let C := 1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2)
  have hi := (exp_integrable hp (t:= -2) (by linarith)
    (by have := mul_pos hp.1 hp.2.2.1; linarith)).const_mul C
  apply hi.mono' (hessian_continuous p).aestronglyMeasurable
  filter_upwards [] with y
  rw [Real.norm_eq_abs,hessian,abs_mul,abs_of_pos (exp_pos _)]
  apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
  calc
    _ ≤ |1-GB2.obsDerivative y p|+|k y p| := abs_sub _ _
    _ ≤ _ := by
      rw [abs_of_nonneg (k_bound hp y).1]
      dsimp [C]
      linarith only [coefficient_bound hp y,(k_bound hp y).2]


noncomputable def weightedDensity (p : V) (t y : ℝ) :=
  exp (GB2.logDensity y p+t*y)

theorem weightedDensity_bot {p : V} (hp : p∈GB2.domain) {t : ℝ}
    (ht : 0<p 0*p 1+t) :
    Tendsto (weightedDensity p t) atBot (𝓝 0) := by
  let C := log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 1*p 0*log (p 3)
  have H : Tendsto (fun y : ℝ ↦ exp (C+(p 0*p 1+t)*y)) atBot (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_atBot_add_const_left _ C (tendsto_id.const_mul_atBot ht))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ (exp_pos _).le)
  refine Eventually.of_forall fun y ↦ ?_
  unfold GB2.logDensity
  rw [GB2LogLaw.logDensity_eq]
  apply exp_le_exp.mpr
  dsimp [C]
  have hn : 0≤log (1+exp (p 0*(y-log (p 3)))) := (BetaPrime.softplus_bounds _).1
  nlinarith [mul_nonneg (add_nonneg hp.2.1.le hp.2.2.1.le) hn]

theorem weightedDensity_top {p : V} (hp : p∈GB2.domain) {t : ℝ}
    (ht : -p 0*p 2+t<0) :
    Tendsto (weightedDensity p t) atTop (𝓝 0) := by
  let C := log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)+p 2*p 0*log (p 3)
  have H : Tendsto (fun y : ℝ ↦ exp (C+(-p 0*p 2+t)*y)) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp
      (tendsto_atBot_add_const_left _ C (tendsto_id.const_mul_atTop_of_neg ht))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ (exp_pos _).le)
  refine Eventually.of_forall fun y ↦ ?_
  unfold GB2.logDensity
  rw [GB2LogLaw.logDensity_eq]
  apply exp_le_exp.mpr
  dsimp [C]
  have hn : p 0*(y-log (p 3))≤log (1+exp (p 0*(y-log (p 3)))) := by
    nth_rw 1 [← log_exp (p 0*(y-log (p 3)))]
    exact log_le_log (exp_pos _) (by linarith)
  nlinarith [mul_nonneg (add_nonneg hp.2.1.le hp.2.2.1.le) (sub_nonneg.mpr hn)]

theorem weightedDensity_deriv (p : V) (t y : ℝ) :
    HasDerivAt (weightedDensity p t)
      ((GB2.obsDerivative y p+t)*weightedDensity p t y) y := by
  have h := ((GB2.hasDerivAt_observation y p).add
    ((hasDerivAt_id y).const_mul t)).exp
  convert h using 1
  · rfl
  · simp [weightedDensity,mul_comm]

theorem integral_density_mul (p : V) (f : ℝ → ℝ) :
    (∫ y, f y ∂GB2.law p) = ∫ y, exp (GB2.logDensity y p)*f y := by
  rw [GB2.law,GB2LogLaw.law,integral_withDensity_eq_integral_toReal_smul
    (GB2LogLaw.measurable_logDensity _ _ _ _).exp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [GB2.logDensity,ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]

theorem integrable_density_mul (p : V) (f : ℝ → ℝ) :
    Integrable f (GB2.law p) ↔ Integrable (fun y ↦ exp (GB2.logDensity y p)*f y) := by
  rw [GB2.law,GB2LogLaw.law,integrable_withDensity_iff_integrable_smul'
    (GB2LogLaw.measurable_logDensity _ _ _ _).exp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [GB2.logDensity,ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]

theorem score_centered {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    (∫ y,score y p ∂GB2.law p)=0 := by
  have hder (y : ℝ) : HasDerivAt (weightedDensity p (-1))
      (-(exp (GB2.logDensity y p)*score y p)) y := by
    convert weightedDensity_deriv p (-1) y using 1
    unfold weightedDensity score
    rw [exp_add]
    ring
  have hi := ((integrable_density_mul p _).mp (score_integrable hp hreg)).neg
  have hbot := weightedDensity_bot hp (t:= -1) (by linarith)
  have htop := weightedDensity_top hp (t:= -1) (by
    have h := mul_pos hp.1 hp.2.2.1
    linarith)
  have he := integral_of_hasDerivAt_of_tendsto hder hi hbot htop
  rw [integral_neg,sub_self,neg_eq_zero] at he
  rw [integral_density_mul]
  exact he

/-- Bartlett identity for the moving-threshold score. Both boundary terms
are zero under the strict edge exponent >2; no fixed common-support
differentiation of the log likelihood is used. -/
theorem mean_hessian {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    (∫ y,hessian y p ∂GB2.law p)= -(∫ y,(score y p)^2 ∂GB2.law p) := by
  let G (y : ℝ) := (GB2.obsDerivative y p-1)*weightedDensity p (-2) y
  have hder (y : ℝ) : HasDerivAt G
      (exp (GB2.logDensity y p)*(hessian y p+(score y p)^2)) y := by
    have H := ((obsDerivative_deriv y p).sub_const 1).mul (weightedDensity_deriv p (-2) y)
    convert H using 1
    unfold weightedDensity score hessian
    rw [exp_add,mul_pow,← exp_nat_mul]
    norm_num
    ring
  have hi := (integrable_density_mul p _).mp ((hessian_integrable hp hreg).add
    (score_sq_integrable hp hreg))
  have hbot : Tendsto G atBot (𝓝 0) := by
    have H := ((GB2.obsDerivative_atBot hp).sub_const 1).mul
      (weightedDensity_bot hp (t:= -2) (by linarith))
    simpa [G] using H
  have htop : Tendsto G atTop (𝓝 0) := by
    have H := ((GB2.obsDerivative_atTop hp).sub_const 1).mul
      (weightedDensity_top hp (t:= -2) (by have hh := mul_pos hp.1 hp.2.2.1; linarith))
    simpa [G] using H
  have he := integral_of_hasDerivAt_of_tendsto hder hi hbot htop
  rw [sub_self,← integral_density_mul] at he
  have H := integral_add (hessian_integrable hp hreg) (score_sq_integrable hp hreg)
  change (∫ y,hessian y p+(score y p)^2 ∂GB2.law p)=_ at H
  rw [H] at he
  linarith


/-- Reported threshold information, with all remaining coefficients
held. This is in physical threshold units, not log threshold units. -/
noncomputable def informationScalar (p : V) : ℝ :=
  ∫ y,(score y p)^2 ∂GB2.law p

theorem information_pos {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    0 < informationScalar p := by
  unfold informationScalar
  apply lt_of_le_of_ne' (integral_nonneg fun y ↦ sq_nonneg _)
  intro hn
  have hae := (integral_eq_zero_iff_of_nonneg_ae
    (ae_of_all _ fun y ↦ sq_nonneg (score y p)) (score_sq_integrable hp hreg)).mp hn
  have he : (fun y ↦ score y p) =ᵐ[GB2.law p] (fun _ ↦ 0) := by
    filter_upwards [hae] with y hy
    change (score y p)^2=0 at hy
    nlinarith
  have hac : (volume : Measure ℝ)≪GB2.law p := GB2LogLaw.law_volume_ac _ _ _ _
  have hfun := Measure.eq_of_ae_eq (hac.ae_eq he) (score_continuous p) continuous_const
  have hobs : (fun y ↦ GB2.obsDerivative y p) = fun _ ↦ 1 := by
    funext y
    have h := congrFun hfun y
    change (1-GB2.obsDerivative y p)*exp (-y)=0 at h
    have h' := (mul_eq_zero.mp h).resolve_right (exp_pos _).ne'
    linarith
  have hlim := GB2.obsDerivative_atBot hp
  rw [hobs] at hlim
  have hh := tendsto_nhds_unique hlim tendsto_const_nhds
  linarith

open RealInnerProductSpace Matrix
open scoped Matrix InnerProductSpace

local notation "U" => EuclideanSpace ℝ (Fin 1)

noncomputable def vectorScore (y : ℝ) (p : V) : U :=
  WithLp.toLp 2 ![score y p]

noncomputable def information (p : V) : Matrix (Fin 1) (Fin 1) ℝ :=
  Matrix.diagonal fun _ ↦ informationScalar p

theorem scoreMoments {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    ScoreMoments (GB2.law p) (fun y ↦ vectorScore y p) (information p) := by
  let := GB2.law_isProbabilityMeasure hp
  have hs : MemLp (fun y ↦ score y p) 2 (GB2.law p) :=
    (memLp_two_iff_integrable_sq (score_continuous p).aestronglyMeasurable).mpr
      (score_sq_integrable hp hreg)
  have hpj (v : U) (y : ℝ) : ⟪vectorScore y p,v⟫_ℝ=score y p*v 0 := by
    simp [vectorScore,PiLp.inner_apply,mul_comm]
  have hmem (v : U) : MemLp (fun y ↦ ⟪vectorScore y p,v⟫_ℝ) 2 (GB2.law p) := by
    simpa only [hpj] using hs.mul_const (v 0)
  have hmean (v : U) : (∫ y,⟪vectorScore y p,v⟫_ℝ ∂GB2.law p)=0 := by
    simp_rw [hpj]
    rw [integral_mul_const,score_centered hp hreg,zero_mul]
  refine ⟨Matrix.posDef_diagonal_iff.mpr (fun _ ↦ information_pos hp hreg),?_,hmem,hmean,?_⟩
  · apply (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp
    apply measurable_pi_iff.mpr
    intro i
    fin_cases i
    exact (score_continuous p).measurable
  · intro v
    rw [variance_eq_integral (hmem v).aemeasurable,hmean v]
    simp only [sub_zero,hpj,mul_pow]
    rw [integral_mul_const,real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [information,Matrix.mulVec,dotProduct,informationScalar]
    ring

end Asymptotics.ParetoClanThreshold
end
