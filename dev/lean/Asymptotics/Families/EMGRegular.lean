module

public import UnivariateML.Family.FinishEMG
public import UnivariateML.Family.RBEMG
public import Asymptotics.Confine.Blocks
public import Asymptotics.Families.Foldnorm
public import Asymptotics.Local.Gaussian
public import Asymptotics.Held.CoordinateGeneral
import all UnivariateML.Family.SkewLSEMG
import all UnivariateML.Family.RBEMG
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Probability.Moments.IntegrableExpMul
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory Real ProbabilityTheory Matrix RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.EMGRegular

open UnivariateML.SkewLSGaussian

abbrev Parameter := EuclideanSpace ℝ (Fin 3)
-- Coordinates: location, Gaussian scale, exponential rate.
def domain : Set Parameter := {p | 0 < p 1 ∧ 0 < p 2}

noncomputable def density (p : Parameter) (x : ℝ) : ℝ :=
  UnivariateML.SkewLSEMG.density (p 2) (p 0) (p 1) x

noncomputable def logDensity (x : ℝ) (p : Parameter) : ℝ := Real.log (density p x)

theorem density_pos {p : Parameter} (hp : p ∈ domain) (x : ℝ) : 0 < density p x :=
  UnivariateML.SkewLSEMG.density_positive hp.2 _ _

theorem logDensity_formula {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    logDensity x p = log (p 2)+(p 2*p 1)^2/2-p 2*(x-p 0)+log (Φ ((x-p 0)/p 1-p 2*p 1)) := by
  unfold logDensity density UnivariateML.SkewLSEMG.density
  rw [log_mul (mul_ne_zero hp.2.ne' (exp_ne_zero _)) (cdf_pos _).ne',
    log_mul hp.2.ne' (exp_ne_zero _),log_exp]
  ring

theorem density_continuous (p : Parameter) : Continuous (density p) := by
  unfold density UnivariateML.SkewLSEMG.density
  exact (continuous_const.mul (Real.continuous_exp.comp (by fun_prop))).mul
    (cdf_continuous.comp (by fun_prop))

theorem density_gaussian_bound {p : Parameter} (hp : p ∈ domain) {x : ℝ} (hx : x ≤ p 0) :
    density p x ≤ φ ((x-p 0)/p 1)/p 1 :=
  (UnivariateML.SkewLSEMG.normal_dominates_at_held_location hp.2 hp.1 hx).le

theorem density_exponential_bound {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    density p x ≤ p 2*exp ((p 2*p 1)^2/2-p 2*(x-p 0)) := by
  unfold density UnivariateML.SkewLSEMG.density
  exact mul_le_of_le_one_right (mul_pos hp.2 (exp_pos _)).le (cdf_lt_one _).le

/-- Exponential absolute tail, uniform on positive bounded scale/rate boxes. -/
theorem density_box_bound {a b c d L : ℝ} (ha : 0 < a) (hc : 0 < c) (hL : 0 ≤ L)
    {p : Parameter} (hp : |p 0| ≤ L ∧ a ≤ p 1 ∧ p 1 ≤ b ∧ c ≤ p 2 ∧ p 2 ≤ d) (x : ℝ) :
    density p x ≤
      (φ 0/a*exp (1/2)+d*exp ((d*b)^2/2))*exp (min c (1/b)*L)*exp (-(min c (1/b))* |x|) := by
  have hp1 : 0 < p 1 := ha.trans_le hp.2.1
  have hp2 : 0 < p 2 := hc.trans_le hp.2.2.2.1
  have hb : 0 < b := hp1.trans_le hp.2.2.1
  have hd : 0 < d := hp2.trans_le hp.2.2.2.2
  let u := min c (1/b)
  have hu : 0 < u := lt_min hc (by positivity)
  have htri : |x|-L ≤ |x-p 0| := by
    have h := abs_sub_le x (p 0) 0
    simp only [sub_zero] at h
    linarith [h,hp.1]
  have hφ := phi_pos 0
  have hce : φ 0/a*exp (1/2)+d*exp ((d*b)^2/2) ≥ 0 := by positivity
  have htail : exp (-u* |x-p 0|) ≤ exp (u*L)*exp (-u* |x|) := by
    rw [← exp_add]
    apply exp_le_exp.mpr
    nlinarith [mul_le_mul_of_nonneg_left htri hu.le]
  by_cases hx : x ≤ p 0
  · have h := density_gaussian_bound (p := p) ⟨hp1,hp2⟩ hx
    have h1 : (1/b) ≤ (p 1)⁻¹ := by
      simpa [one_div] using (inv_le_inv₀ hb hp1).mpr hp.2.2.1
    have h2 : u ≤ (p 1)⁻¹ := (min_le_right _ _).trans h1
    have he : -( ((x-p 0)/p 1)^2/2) ≤ 1/2-u* |x-p 0| := by
      have hs := sq_nonneg (|x-p 0|/p 1-1)
      have hh := mul_le_mul_of_nonneg_right h2 (abs_nonneg (x-p 0))
      have hh' : u* |x-p 0| ≤ |x-p 0|/p 1 := by
        simpa [div_eq_mul_inv,mul_comm] using hh
      rw [show ((x-p 0)/p 1)^2 = (|x-p 0|/p 1)^2 by rw [div_pow,div_pow,sq_abs]]
      nlinarith only [hs,hh']
    have hφx : φ ((x-p 0)/p 1) = φ 0*exp (-(((x-p 0)/p 1)^2/2)) := by simp [phi_formula]
    rw [hφx] at h
    calc
      density p x ≤ φ 0 / a * exp (1/2-u* |x-p 0|) := by
        refine h.trans ?_
        have hh := (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left (exp_le_exp.mpr he) hφ.le) hp1.le).trans
          (div_le_div_of_nonneg_left (by positivity) ha hp.2.1)
        convert hh using 1 <;> ring
      _ = φ 0/a*exp (1/2)*exp (-u* |x-p 0|) := by rw [sub_eq_add_neg,exp_add]; ring
      _ ≤ _ := by
        have h₀ := mul_le_mul_of_nonneg_left htail (show 0 ≤ φ 0/a*exp (1/2) by positivity)
        refine h₀.trans ?_
        change _ ≤ (φ 0/a*exp (1/2)+d*exp ((d*b)^2/2))*exp (u*L)*exp (-u* |x|)
        have hle : φ 0/a*exp (1/2) ≤ φ 0/a*exp (1/2)+d*exp ((d*b)^2/2) := le_add_of_nonneg_right (by positivity)
        convert mul_le_mul_of_nonneg_right hle (mul_nonneg (exp_pos _).le (exp_pos _).le : 0 ≤ exp (u*L)*exp (-u* |x|)) using 1 <;> ring
  · have h := density_exponential_bound (p := p) ⟨hp1,hp2⟩ x
    have hrate : u ≤ p 2 := (min_le_left _ _).trans hp.2.2.2.1
    have hk : p 2*p 1 ≤ d*b := mul_le_mul hp.2.2.2.2 hp.2.2.1 hp1.le hd.le
    have hk2 := pow_le_pow_left₀ (mul_nonneg hp2.le hp1.le) hk 2
    have he : (p 2*p 1)^2/2-p 2*(x-p 0) ≤ (d*b)^2/2-u* |x-p 0| := by
      rw [abs_of_nonneg (sub_nonneg.mpr (le_of_not_ge hx))]
      nlinarith [mul_le_mul_of_nonneg_right hrate (sub_nonneg.mpr (le_of_not_ge hx))]
    calc
      _ ≤ d*exp ((d*b)^2/2-u* |x-p 0|) :=
        h.trans (mul_le_mul hp.2.2.2.2 (exp_le_exp.mpr he) (exp_pos _).le hd.le)
      _ = d*exp ((d*b)^2/2)*exp (-u* |x-p 0|) := by rw [sub_eq_add_neg,exp_add]; ring
      _ ≤ _ := by
        have h₀ := mul_le_mul_of_nonneg_left htail (show 0 ≤ d*exp ((d*b)^2/2) by positivity)
        refine h₀.trans ?_
        change _ ≤ (φ 0/a*exp (1/2)+d*exp ((d*b)^2/2))*exp (u*L)*exp (-u* |x|)
        have hle : d*exp ((d*b)^2/2) ≤ φ 0/a*exp (1/2)+d*exp ((d*b)^2/2) := le_add_of_nonneg_left (by positivity)
        convert mul_le_mul_of_nonneg_right hle (mul_nonneg (exp_pos _).le (exp_pos _).le : 0 ≤ exp (u*L)*exp (-u* |x|)) using 1 <;> ring

theorem integrable_abs_pow_exp {c : ℝ} (hc : 0 < c) (k : ℕ) :
    Integrable (fun x : ℝ ↦ |x| ^k*exp (-c* |x|)) := by
  have hp : IntegrableOn (fun x : ℝ ↦ x^k*exp (-c*x)) (Ioi 0) := by
    simpa only [rpow_natCast,rpow_one,neg_mul] using
      (integrableOn_rpow_mul_exp_neg_mul_rpow (p := 1) (s := (k:ℝ)) (b := c)
        (by linarith [Nat.cast_nonneg (α := ℝ) k]) one_pos hc)
  let F (x : ℝ) := |x| ^k*exp (-c* |x|)
  have hplus : IntegrableOn F (Ioi 0) :=
    hp.congr_fun (fun x hx ↦ by simp [F,abs_of_pos (show 0 < x from hx)]) measurableSet_Ioi
  have hminus : IntegrableOn F (Iic 0) := by
    have h : IntegrableOn (fun x : ℝ ↦ F (-x)) (Iic 0) :=
      IntegrableOn.comp_neg_Iic (by simpa only [neg_zero] using
        (Iff.mpr integrableOn_Ici_iff_integrableOn_Ioi hplus))
    exact h.congr_fun (fun x _ ↦ by simp [F]) measurableSet_Iic
  rw [← integrableOn_univ,← Iic_union_Ioi (a := (0:ℝ))]
  exact hminus.union hplus

theorem density_has_tail {p : Parameter} (hp : p ∈ domain) :
    ∃ C > 0, ∃ c > 0, ∀ x : ℝ, density p x ≤ C*exp (-c* |x|) := by
  let c := min (p 2) (1/p 1)
  let C := (φ 0/p 1*exp (1/2)+p 2*exp ((p 2*p 1)^2/2))*exp (c* |p 0|)
  have hφ := phi_pos 0
  have h1 := hp.1
  have h2 := hp.2
  exact ⟨C,by dsimp [C]; positivity,c,lt_min hp.2 (by positivity),
    fun x ↦ density_box_bound hp.1 hp.2 (abs_nonneg _) (p := p)
      ⟨le_rfl,le_rfl,le_rfl,le_rfl,le_rfl⟩ x⟩

theorem density_weight_integrable {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Integrable (fun x : ℝ ↦ |x| ^k*density p x) := by
  obtain ⟨C,hC,c,hc,h⟩ := density_has_tail hp
  apply ((integrable_abs_pow_exp hc k).const_mul C).mono'
    ((continuous_abs.pow k).mul (density_continuous p)).aestronglyMeasurable
  refine ae_of_all _ fun x ↦ ?_
  change ‖|x| ^k*density p x‖ ≤ C*(|x| ^k*exp (-c* |x|))
  rw [Real.norm_of_nonneg (mul_nonneg (pow_nonneg (abs_nonneg _) _) (density_pos hp x).le)]
  have hh := mul_le_mul_of_nonneg_left (h x) (pow_nonneg (abs_nonneg x) k)
  convert hh using 1 <;> ring

theorem density_integrable {p : Parameter} (hp : p ∈ domain) : Integrable (density p) := by
  simpa using density_weight_integrable hp 0

theorem density_tendsto_top {p : Parameter} (hp : p ∈ domain) :
    Tendsto (density p) atTop (𝓝 0) := by
  obtain ⟨C,hC,c,hc,h⟩ := density_has_tail hp
  have ht : Tendsto (fun x : ℝ ↦ c* |x|) atTop atTop :=
    (tendsto_abs_atTop_atTop).const_mul_atTop hc
  have he := (tendsto_exp_neg_atTop_nhds_zero.comp ht).const_mul C
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun x : ℝ ↦ C*exp (-c* |x|)) atTop (𝓝 0) by simpa [Function.comp_def,neg_mul] using he)
    (Eventually.of_forall fun x ↦ (density_pos hp x).le)
    (Eventually.of_forall h)

theorem density_tendsto_bot {p : Parameter} (hp : p ∈ domain) :
    Tendsto (density p) atBot (𝓝 0) := by
  obtain ⟨C,hC,c,hc,h⟩ := density_has_tail hp
  have ht : Tendsto (fun x : ℝ ↦ c* |x|) atBot atTop :=
    (tendsto_abs_atBot_atTop).const_mul_atTop hc
  have he := (tendsto_exp_neg_atTop_nhds_zero.comp ht).const_mul C
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun x : ℝ ↦ C*exp (-c* |x|)) atBot (𝓝 0) by simpa [Function.comp_def,neg_mul] using he)
    (Eventually.of_forall fun x ↦ (density_pos hp x).le)
    (Eventually.of_forall h)

noncomputable def cdfFn (p : Parameter) (x : ℝ) : ℝ :=
  Φ ((x-p 0)/p 1)-exp ((p 2*p 1)^2/2-p 2*(x-p 0))*Φ ((x-p 0)/p 1-p 2*p 1)

theorem cdfFn_deriv {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    HasDerivAt (cdfFn p) (density p x) x := by
  let z := (x-p 0)/p 1
  let k := p 2*p 1
  have hz := ((hasDerivAt_id x).sub_const (p 0)).div_const (p 1)
  have hE := ((hasDerivAt_id x).sub_const (p 0)).const_mul (p 2) |>.const_sub (k^2/2) |>.exp
  have h := ((cdf_hasDerivAt z).comp x hz).sub
    (hE.mul ((cdf_hasDerivAt (z-k)).comp x (hz.sub_const k)))
  have hφ : exp (k^2/2-p 2*(x-p 0))*φ (z-k) = φ z := by
    rw [phi_formula,phi_formula]
    have he : k^2/2-p 2*(x-p 0) + -((z-k)^2/2) = -(z^2/2) := by
      dsimp [k,z]
      field_simp [hp.1.ne']
      ring
    rw [← he,exp_add]
    ring
  convert h using 1
  · rfl
  · change density p x = φ z*(1/p 1)-
      (exp (k^2/2-p 2*(x-p 0))*(-(p 2*1))*Φ (z-k)+
        exp (k^2/2-p 2*(x-p 0))*(φ (z-k)*(1/p 1)))
    change p 2*exp (k^2/2-p 2*(x-p 0))*Φ (z-k) = _
    linear_combination hφ / p 1

theorem cdfFn_eq {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    cdfFn p x = Φ ((x-p 0)/p 1)-density p x/p 2 := by
  unfold cdfFn density UnivariateML.SkewLSEMG.density
  congr 1
  field_simp [hp.2.ne']

theorem cdfFn_top {p : Parameter} (hp : p ∈ domain) :
    Tendsto (cdfFn p) atTop (𝓝 1) := by
  have hz : Tendsto (fun x : ℝ ↦ (x-p 0)/p 1) atTop atTop :=
    (tendsto_atTop_add_const_right atTop (-(p 0)) tendsto_id).atTop_div_const hp.1
  have h := (cdf_atTop.comp hz).sub ((density_tendsto_top hp).div_const (p 2))
  simpa only [Function.comp_def,zero_div,sub_zero,← cdfFn_eq hp] using h

theorem cdfFn_bot {p : Parameter} (hp : p ∈ domain) :
    Tendsto (cdfFn p) atBot (𝓝 0) := by
  have hz : Tendsto (fun x : ℝ ↦ (x-p 0)/p 1) atBot atBot :=
    (tendsto_atBot_add_const_right atBot (-(p 0)) tendsto_id).atBot_div_const hp.1
  have h := (cdf_atBot.comp hz).sub ((density_tendsto_bot hp).div_const (p 2))
  simpa only [Function.comp_def,zero_div,sub_zero,← cdfFn_eq hp] using h

theorem density_normalized {p : Parameter} (hp : p ∈ domain) : ∫ x, density p x = 1 := by
  simpa using integral_of_hasDerivAt_of_tendsto (cdfFn_deriv hp) (density_integrable hp)
    (cdfFn_bot hp) (cdfFn_top hp)

noncomputable def law (p : Parameter) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density p x))

theorem law_probability {p : Parameter} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp) (ae_of_all _ fun x ↦ (density_pos hp x).le),
    density_normalized hp,ENNReal.ofReal_one]

theorem law_integral {p : Parameter} (hp : p ∈ domain) (f : ℝ → ℝ) :
    (∫ x, f x ∂law p) = ∫ x, density p x*f x := by
  rw [law,integral_withDensity_eq_integral_toReal_smul
    ((density_continuous p).measurable.ennreal_ofReal) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos hp _).le,smul_eq_mul]

theorem law_moment {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Integrable (fun x : ℝ ↦ |x| ^k) (law p) := by
  rw [law,integrable_withDensity_iff_integrable_smul'
    ((density_continuous p).measurable.ennreal_ofReal) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_pos hp _).le,smul_eq_mul,mul_comm (density p _)]
  exact density_weight_integrable hp k

noncomputable def R (z : ℝ) := φ z/Φ z
noncomputable def T (z : ℝ) := -R z*(z+R z)

theorem R_pos (z : ℝ) : 0 < R z := div_pos (phi_pos _) (cdf_pos _)
theorem R_deriv (z : ℝ) : HasDerivAt R (T z) z := by
  have h := (phi_hasDerivAt z).div (cdf_hasDerivAt z) (cdf_pos z).ne'
  convert h using 1 <;> first | rfl | (unfold T R; field_simp [(cdf_pos z).ne']; ring)

theorem R_continuous : Continuous R :=
  continuous_iff_continuousAt.mpr fun z ↦ (R_deriv z).continuousAt

theorem R_antitone : Antitone R := by
  apply antitone_of_deriv_nonpos (fun z ↦ (R_deriv z).differentiableAt)
  intro z
  rw [(R_deriv z).deriv,T]
  have h : 0 < z+R z := by
    unfold R
    rw [show z+φ z/Φ z = (φ z+z*Φ z)/Φ z by field_simp [(cdf_pos z).ne']; ring]
    exact div_pos (phi_add_mul_cdf_pos z) (cdf_pos z)
  exact mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (R_pos z).le) h.le

theorem R_growth : ∃ C : ℝ, 1 ≤ C ∧ ∀ z, R z ≤ C*(1+|z|) := by
  have hφ := phi_pos 0
  have hφ0 : φ 0 = 1/sqrt (2*π) := by simp [phi_formula]
  obtain ⟨M,hM⟩ := eventually_atTop.mp (mills.eventually
    (Ioi_mem_nhds (show φ 0/2 < 1/sqrt (2*π) by rw [← hφ0]; linarith [hφ])))
  let A := max M 1
  let C := max (R (-A)) 2
  have hC : 1 ≤ C := le_trans (by norm_num) (le_max_right _ _)
  refine ⟨C,hC,fun z ↦ ?_⟩
  by_cases hz : -A ≤ z
  · have h := R_antitone hz
    have h' : R (-A) ≤ C := le_max_left _ _
    have hc : 0 ≤ C := by linarith
    nlinarith [mul_nonneg hc (abs_nonneg z)]
  · have hy : A ≤ -z := by linarith
    have hypos : 0 < -z := zero_lt_one.trans_le ((le_max_right _ _).trans hy)
    have h := hM (-z) ((le_max_left _ _).trans hy)
    rw [neg_neg] at h
    have hφz : φ z = φ 0*exp (-(z^2/2)) := by simp [phi_formula]
    have hh : R z ≤ 2*(-z) := by
      unfold R
      apply (div_le_iff₀ (cdf_pos z)).mpr
      have h' := mul_le_mul_of_nonneg_right h.le (exp_pos (-(z^2/2))).le
      rw [neg_sq] at h'
      have he : -z*exp (z^2/2)*Φ z*exp (-(z^2/2)) = -z*Φ z := by
        rw [show -z*exp (z^2/2)*Φ z*exp (-(z^2/2)) =
          (-z*Φ z)*(exp (z^2/2)*exp (-(z^2/2))) by ring,← exp_add,add_neg_cancel,exp_zero,mul_one]
      rw [he] at h'
      rw [hφz]
      linarith
    rw [abs_of_neg (neg_pos.mp hypos)]
    nlinarith [mul_le_mul_of_nonneg_right (le_max_right (R (-A)) 2) hypos.le]

noncomputable def RC : ℝ := R_growth.choose

theorem RC_spec : 1 ≤ RC ∧ ∀ z, R z ≤ RC*(1+|z|) := R_growth.choose_spec

theorem log_cdf_bound (z : ℝ) :
    |log (Φ z)| ≤ |log (φ 0)|+z^2/2+RC*(1+|z|) := by
  rw [abs_of_nonpos (log_nonpos (cdf_pos z).le (cdf_lt_one z).le)]
  have hlog : log (R z) = log (φ 0)-z^2/2-log (Φ z) := by
    unfold R
    rw [log_div (phi_pos z).ne' (cdf_pos z).ne',
      show φ z = φ 0*exp (-(z^2/2)) by simp [phi_formula],
      log_mul (phi_pos 0).ne' (exp_ne_zero _),log_exp]
    ring
  linarith [log_le_sub_one_of_pos (R_pos z),(RC_spec.2 z),neg_abs_le (log (φ 0))]

theorem logDensity_measurable (p : Parameter) : Measurable (fun x ↦ logDensity x p) :=
  measurable_log.comp (density_continuous p).measurable

theorem logDensity_continuousOn (x : ℝ) : ContinuousOn (logDensity x) domain := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
  have h0 := (pr 0).continuous.continuousOn (s := domain)
  have h1 := (pr 1).continuous.continuousOn (s := domain)
  have h2 := (pr 2).continuous.continuousOn (s := domain)
  have hz := (((continuousOn_const (c := x)).sub h0).div h1 (fun p hp ↦ hp.1.ne')).sub (h2.mul h1)
  have hE := ((h2.mul h1).pow 2 |>.div_const 2).sub (h2.mul ((continuousOn_const (c := x)).sub h0))
  have h := ((h2.log (fun p hp ↦ hp.2.ne')).add hE).add
    ((cdf_continuous.comp_continuousOn hz).log (fun p _ ↦ (cdf_pos _).ne'))
  apply h.congr
  intro p hp
  rw [logDensity_formula hp]
  simp [pr,Pi.add_apply,Pi.sub_apply,Pi.mul_apply,Pi.div_apply,Pi.pow_apply,Function.comp_apply]
  ring

theorem exists_log_envelope {p : Parameter} (hp : p ∈ domain) :
    ∃ C > 0, ∀ x : ℝ, |logDensity x p| ≤ C*(1+|x| ^2) := by
  let a := (p 1)⁻¹
  let b := |p 0| *(p 1)⁻¹+p 2*p 1
  let C := 1+|log (p 2)|+(p 2*p 1)^2/2+p 2* |p 0|+p 2+
    |log (φ 0)|+a^2+b^2+RC*(1+a+b)
  have ha : 0 < a := inv_pos.mpr hp.1
  have hb : 0 ≤ b := by dsimp [b]; have h1 := hp.1; have h2 := hp.2; positivity
  have hRC : 0 ≤ RC := by linarith [RC_spec.1]
  have h1 := hp.1
  have h2 := hp.2
  refine ⟨C,by dsimp [C]; positivity,fun x ↦ ?_⟩
  let z := (x-p 0)/p 1-p 2*p 1
  have hz : |z| ≤ a* |x|+b := by
    dsimp [z,a,b]
    refine (abs_sub _ _).trans ?_
    rw [abs_div,abs_of_pos hp.1,abs_mul,abs_of_pos hp.2,abs_of_pos hp.1]
    have h := div_le_div_of_nonneg_right (abs_sub x (p 0)) hp.1.le
    simp only [div_eq_mul_inv] at h ⊢
    linarith
  have hzs := pow_le_pow_left₀ (abs_nonneg z) hz 2
  rw [sq_abs] at hzs
  have hzs' : z^2/2 ≤ a^2* |x| ^2+b^2 := by nlinarith [sq_nonneg (a* |x|-b)]
  have hRz := mul_le_mul_of_nonneg_left hz hRC
  have hcoef := log_cdf_bound z
  have hx : |x| ≤ 1+|x| ^2 := by nlinarith [sq_nonneg (|x|-1/2)]
  have htri := mul_le_mul_of_nonneg_left (abs_sub x (p 0)) hp.2.le
  rw [logDensity_formula hp]
  have h := abs_add_le (log (p 2)+(p 2*p 1)^2/2-p 2*(x-p 0)) (log (Φ z))
  refine h.trans ?_
  have h' := abs_sub (log (p 2)+(p 2*p 1)^2/2) (p 2*(x-p 0))
  have h'' := abs_add_le (log (p 2)) ((p 2*p 1)^2/2)
  rw [abs_of_nonneg (show 0 ≤ (p 2*p 1)^2/2 by positivity)] at h''
  rw [abs_mul,abs_of_pos hp.2] at h'
  dsimp [C]
  nlinarith [mul_nonneg (abs_nonneg (log (p 2))) (sq_nonneg |x|), mul_nonneg (show 0 ≤ (p 2*p 1)^2/2 by positivity) (sq_nonneg |x|), mul_nonneg (mul_nonneg hp.2.le (abs_nonneg (p 0))) (sq_nonneg |x|), mul_nonneg (abs_nonneg (log (φ 0))) (sq_nonneg |x|), mul_nonneg (sq_nonneg b) (sq_nonneg |x|), mul_nonneg (mul_nonneg hRC (add_nonneg (by norm_num : (0:ℝ) ≤ 1) hb)) (sq_nonneg |x|), mul_le_mul_of_nonneg_left hx hp.2.le, mul_le_mul_of_nonneg_left hx (mul_nonneg hRC ha.le)]

theorem integrable_logDensity {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  letI := law_probability hp
  obtain ⟨C,hC,h⟩ := exists_log_envelope hw
  exact (((integrable_const (1:ℝ)).add (law_moment hp 2)).const_mul C).mono'
    (logDensity_measurable w).aestronglyMeasurable
    (ae_of_all _ fun x ↦ by simpa [Real.norm_eq_abs,mul_comm] using h x)

noncomputable def intercept (p : Parameter) := log (p 2)+(p 2*p 1)^2/2+p 2*p 0

theorem log_right_limit {p : Parameter} (hp : p ∈ domain) :
    Tendsto (fun x : ℝ ↦ logDensity x p+p 2*x) atTop (𝓝 (intercept p)) := by
  have hz : Tendsto (fun x : ℝ ↦ (x-p 0)/p 1-p 2*p 1) atTop atTop := by
    have h := (tendsto_atTop_add_const_right atTop (-(p 0)) tendsto_id).atTop_div_const hp.1
    exact tendsto_atTop_add_const_right atTop (-(p 2*p 1)) h
  have h := (continuousAt_log one_ne_zero).tendsto.comp (cdf_atTop.comp hz)
  rw [Real.log_one] at h
  have hh := h.const_add (intercept p)
  rw [add_zero] at hh
  apply hh.congr
  intro x
  rw [logDensity_formula hp]
  unfold intercept
  simp only [Function.comp_apply]
  ring

theorem density_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x, density p x = density w x) : p = w := by
  have hl (x : ℝ) : logDensity x p = logDensity x w := by unfold logDensity; rw [h]
  have ht := (log_right_limit hp).sub (log_right_limit hw)
  have hT : Tendsto (fun x : ℝ ↦ (p 2-w 2)*x) atTop (𝓝 (intercept p-intercept w)) := by
    apply ht.congr
    intro x
    rw [hl x]
    ring
  have hr : p 2 = w 2 := by
    by_contra hne
    rcases lt_or_gt_of_ne (sub_ne_zero.mpr hne) with hh|hh
    · exact (not_tendsto_nhds_of_tendsto_atBot (tendsto_id.const_mul_atTop_of_neg hh) _ hT)
    · exact (not_tendsto_nhds_of_tendsto_atTop (tendsto_id.const_mul_atTop hh) _ hT)
  have hi : intercept p = intercept w := tendsto_nhds_unique (log_right_limit hp)
    ((log_right_limit hw).congr fun x ↦ by rw [hl x,hr])
  have hz (x : ℝ) : (x-p 0)/p 1-p 2*p 1 = (x-w 0)/w 1-w 2*w 1 := by
    apply cdf_strictMono.injective
    apply Real.log_injOn_pos (cdf_pos _) (cdf_pos _)
    have hh := hl x
    rw [logDensity_formula hp,logDensity_formula hw] at hh
    unfold intercept at hi
    rw [hr] at hi hh ⊢
    linarith [mul_comm (w 2) x]
  have hz0 := hz 0
  have hz1 := hz 1
  have hscale : p 1 = w 1 := by
    have hh : 1/p 1=1/w 1 := by linear_combination hz1-hz0
    exact inv_injective (by simpa [one_div] using hh)
  have hloc : p 0 = w 0 := by
    rw [hscale,hr] at hz0
    field_simp [hw.1.ne'] at hz0
    linarith
  ext i
  fin_cases i <;> assumption

theorem strict_kl {p : Parameter} (hp : p ∈ domain) {r : ℝ → ℝ}
    (hr : ∀ x, 0 < r x) (hc : Continuous r) (hi : Integrable r) (hn : ∫ x, r x = 1)
    (hint : Integrable (fun x ↦ log (r x)) (law p))
    (hne : ∃ x, density p x ≠ r x) :
    (∫ x, log (r x) ∂law p) < ∫ x, logDensity x p ∂law p := by
  let f := density p
  let F := fun x ↦ r x-f x-f x*(log (r x)-logDensity x p)
  have hf (x : ℝ) : 0 < f x := density_pos hp x
  have hF : Continuous F := by
    have hlog : Continuous (fun x ↦ logDensity x p) :=
      (density_continuous p).log fun x ↦ (hf x).ne'
    exact (hc.sub (density_continuous p)).sub ((density_continuous p).mul
      ((hc.log fun x ↦ (hr x).ne').sub hlog))
  have hweight : Integrable (fun x ↦ f x*(log (r x)-logDensity x p)) := by
    have h := hint.sub (integrable_logDensity hp hp)
    rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous p).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    simpa [f,ENNReal.toReal_ofReal (hf _).le,smul_eq_mul] using h
  have hf_i := density_integrable hp
  have he (x : ℝ) : F x = f x*(r x/f x-1-log (r x/f x)) := by
    change r x-f x-f x*(log (r x)-log (f x)) = _
    rw [log_div (hr x).ne' (hf x).ne']
    field_simp [(hf x).ne']
  have hN (x : ℝ) : 0 ≤ F x := by
    rw [he]
    exact mul_nonneg (hf x).le (sub_nonneg.mpr (log_le_sub_one_of_pos (div_pos (hr x) (hf x))))
  obtain ⟨y,hy⟩ := hne
  have hstrict : 0 < F y := by
    rw [he]
    have hd : r y/f y ≠ 1 := by
      intro h
      exact hy ((div_eq_iff (hf y).ne').mp h |>.trans (one_mul _) |>.symm)
    exact mul_pos (hf y) (sub_pos.mpr (log_lt_sub_one_of_pos (div_pos (hr y) (hf y)) hd))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF ((hi.sub hf_i).sub hweight) hN (x := y) hstrict.ne'
  change 0 < ∫ x, r x-f x-f x*(log (r x)-logDensity x p) at hpos
  rw [show (∫ x, r x-f x-f x*(log (r x)-logDensity x p)) =
      (∫ x, r x-f x) - ∫ x, f x*(log (r x)-logDensity x p) from integral_sub (hi.sub hf_i) hweight,
    integral_sub hi hf_i,hn,density_normalized hp,
    ← law_integral hp,integral_sub hint (integrable_logDensity hp hp)] at hpos
  linarith

theorem integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  apply strict_kl hp (density_pos hw) (density_continuous w) (density_integrable hw)
    (density_normalized hw) (integrable_logDensity hp hw)
  by_contra! h
  exact hne (density_identifiable hp hw h).symm

theorem pow_exp_bound {u : ℝ} (hu : 0 ≤ u) (n : ℕ) :
    u^n*exp (-u) ≤ (n.factorial:ℝ) := by
  have h := Real.pow_div_factorial_le_exp u hu n
  have h' := (div_le_iff₀ (show 0 < (n.factorial:ℝ) by positivity)).mp h
  have hh := mul_le_mul_of_nonneg_right h' (exp_pos (-u)).le
  calc
    _ ≤ exp u*(n.factorial:ℝ)*exp (-u) := mul_le_mul_of_nonneg_right h' (exp_pos _).le
    _ = _ := by rw [show exp u*(n.factorial:ℝ)*exp (-u)=(n.factorial:ℝ)*(exp u*exp (-u)) by ring,
      ← exp_add,add_neg_cancel,exp_zero,mul_one]

theorem gaussian_pow2 (z : ℝ) : z^2*exp (-(z^2/2)) ≤ 2 := by
  have h := pow_exp_bound (show 0 ≤ z^2/2 by positivity) 1
  norm_num at h
  nlinarith only [h]

theorem gaussian_pow3 {z : ℝ} (hz : 0 ≤ z) : z^3*exp (-(z^2/2)) ≤ 10 := by
  have h2 := gaussian_pow2 z
  have h4 := pow_exp_bound (show 0 ≤ z^2/2 by positivity) 2
  norm_num at h4
  have hh : z^3 ≤ z^2+z^4 := by nlinarith [mul_nonneg (sq_nonneg z) (sq_nonneg (z-1/2))]
  have he := mul_le_mul_of_nonneg_right hh (exp_pos (-(z^2/2))).le
  nlinarith only [h2,h4,he]

theorem gaussian_pow4 (z : ℝ) : z^4*exp (-(z^2/2)) ≤ 8 := by
  have h := pow_exp_bound (show 0 ≤ z^2/2 by positivity) 2
  norm_num at h
  nlinarith only [h]

noncomputable def pairConst := 8+10*φ 0+4*(φ 0)^2
theorem pairConst_pos : 0 < pairConst := by unfold pairConst; have h := phi_pos 0; positivity

theorem far_pair_bound {p : Parameter} (hp : p ∈ domain) (x : Fin 2 → ℝ)
    (i : Fin 2) (hi : x i ≠ p 0) :
    density p (x 0)*density p (x 1) ≤ pairConst/(|x i-p 0|)^2 := by
  let d := |x i-p 0|
  have hd : 0 < d := abs_pos.mpr (sub_ne_zero.mpr hi)
  have hφ := phi_pos 0
  have hp1 := hp.1
  have hp2 := hp.2
  let z := d/p 1
  have hz : 0 < z := div_pos hd hp.1
  have h2 : z^2*exp (-(z^2/2)) ≤ 2 := gaussian_pow2 z
  have h3 : z^3*exp (-(z^2/2)) ≤ 10 := gaussian_pow3 hz.le
  have hrate := pow_exp_bound (show 0 ≤ p 2*(d/2) by positivity) 2
  norm_num at hrate
  have hA : (p 2)^2*exp (-(p 2*(d/2))) ≤ 8/d^2 := by
    apply (le_div_iff₀ (sq_pos_of_pos hd)).mpr
    nlinarith only [hrate]
  have hB : φ 0*d*((p 1)⁻¹)^3*exp (-(z^2/2)) ≤ 10*φ 0/d^2 := by
    apply (le_div_iff₀ (sq_pos_of_pos hd)).mpr
    have he : φ 0*d*((p 1)⁻¹)^3*exp (-(z^2/2))*d^2 =
        φ 0*(z^3*exp (-(z^2/2))) := by dsimp [z]; ring
    rw [he]
    nlinarith only [mul_le_mul_of_nonneg_left h3 hφ.le]
  have hC : 2*(φ 0)^2*((p 1)⁻¹)^2*exp (-(z^2/2)) ≤ 4*(φ 0)^2/d^2 := by
    apply (le_div_iff₀ (sq_pos_of_pos hd)).mpr
    have he : 2*(φ 0)^2*((p 1)⁻¹)^2*exp (-(z^2/2))*d^2 =
        2*(φ 0)^2*(z^2*exp (-(z^2/2))) := by dsimp [z]; ring
    rw [he]
    nlinarith only [mul_le_mul_of_nonneg_left h2 (show 0 ≤ 2*(φ 0)^2 by positivity)]
  rcases lt_or_gt_of_ne hi with hi'|hi'
  · have h := UnivariateML.RBEMG.gauss_bound_if_left x (p 0) hi' hp.2 hp.1
    simp only [Fin.prod_univ_two] at h
    change density p (x 0)*density p (x 1) ≤ _ at h
    have hd' : p 0-x i = d := by dsimp [d]; rw [abs_of_neg (sub_neg.mpr hi')]; ring
    rw [hd'] at h
    have h' : density p (x 0)*density p (x 1) ≤ 2*(φ 0)^2*((p 1)⁻¹)^2*exp (-(z^2/2)) := by
      refine h.trans ?_
      nlinarith [mul_nonneg (mul_nonneg (sq_nonneg (φ 0)) (sq_nonneg ((p 1)⁻¹))) (exp_pos (-(z^2/2))).le]
    exact h'.trans (hC.trans (div_le_div_of_nonneg_right (by unfold pairConst; linarith) (sq_nonneg d)))
  · have h := UnivariateML.RBEMG.joint_collapse_bound x (p 0) hi' hp.2 hp.1
    dsimp only at h
    simp only [Fin.prod_univ_two] at h
    change density p (x 0)*density p (x 1) ≤ _ at h
    have hd' : x i-p 0 = d := by dsimp [d]; rw [abs_of_pos (sub_pos.mpr hi')]
    rw [hd'] at h
    refine h.trans (max_le ?_ (max_le ?_ ?_))
    · exact hA.trans (div_le_div_of_nonneg_right (by unfold pairConst; nlinarith [sq_nonneg (φ 0)]) (sq_nonneg d))
    · norm_num only [Nat.reduceSub,Nat.reduceAdd,pow_one]
      exact hB.trans (div_le_div_of_nonneg_right (by unfold pairConst; nlinarith [sq_nonneg (φ 0)]) (sq_nonneg d))
    · exact hC.trans (div_le_div_of_nonneg_right (by unfold pairConst; linarith) (sq_nonneg d))

theorem pair_bound {p : Parameter} (hp : p ∈ domain) (x : Fin 2 → ℝ) (hx : x 0 ≠ x 1) :
    density p (x 0)*density p (x 1) ≤ 4*pairConst/(|x 1-x 0|)^2 := by
  have hgap : 0 < |x 1-x 0| := abs_pos.mpr (sub_ne_zero.mpr (Ne.symm hx))
  have htri := abs_sub_le (x 1) (p 0) (x 0)
  rw [abs_sub_comm (p 0) (x 0)] at htri
  have h : ∃ i : Fin 2, |x 1-x 0|/2 ≤ |x i-p 0| := by
    by_contra! h
    linarith [h 0,h 1]
  obtain ⟨i,hi⟩ := h
  have hpos : 0 < |x i-p 0| := (half_pos hgap).trans_le hi
  have hne := sub_ne_zero.mp (abs_pos.mp hpos)
  refine (far_pair_bound hp x i hne).trans ?_
  have hh := div_le_div_of_nonneg_left pairConst_pos.le (sq_pos_of_pos (half_pos hgap))
    (pow_le_pow_left₀ (half_pos hgap).le hi 2)
  convert hh using 1
  ring

theorem far_pair_collapse_bound {p : Parameter} (hp : p ∈ domain) (x : Fin 2 → ℝ)
    (i : Fin 2) (hi : x i ≠ p 0) :
    let d := |x i-p 0|
    density p (x 0)*density p (x 1) ≤
      384/((p 2)^2*d^4)+8*φ 0*p 1/d^3+16*(φ 0)^2*(p 1)^2/d^4 := by
  intro d
  have hd : 0 < d := abs_pos.mpr (sub_ne_zero.mpr hi)
  have hφ := phi_pos 0
  have hp1 := hp.1
  have hp2 := hp.2
  let z := d/p 1
  have hz : 0 < z := div_pos hd hp.1
  have h4 : z^4*exp (-(z^2/2)) ≤ 8 := gaussian_pow4 z
  have hrate := pow_exp_bound (show 0 ≤ p 2*(d/2) by positivity) 4
  norm_num at hrate
  have hA : (p 2)^2*exp (-(p 2*(d/2))) ≤ 384/((p 2)^2*d^4) := by
    apply (le_div_iff₀ (mul_pos (sq_pos_of_pos hp2) (pow_pos hd 4))).mpr
    nlinarith only [hrate]
  have hB : φ 0*d*((p 1)⁻¹)^3*exp (-(z^2/2)) ≤ 8*φ 0*p 1/d^3 := by
    apply (le_div_iff₀ (pow_pos hd 3)).mpr
    have he : φ 0*d*((p 1)⁻¹)^3*exp (-(z^2/2))*d^3 =
        φ 0*p 1*(z^4*exp (-(z^2/2))) := by dsimp [z]; field_simp [hp1.ne']
    rw [he]
    nlinarith only [mul_le_mul_of_nonneg_left h4 (mul_nonneg hφ.le hp1.le)]
  have hC : 2*(φ 0)^2*((p 1)⁻¹)^2*exp (-(z^2/2)) ≤ 16*(φ 0)^2*(p 1)^2/d^4 := by
    apply (le_div_iff₀ (pow_pos hd 4)).mpr
    have he : 2*(φ 0)^2*((p 1)⁻¹)^2*exp (-(z^2/2))*d^4 =
        2*(φ 0)^2*(p 1)^2*(z^4*exp (-(z^2/2))) := by dsimp [z]; field_simp [hp1.ne']
    rw [he]
    nlinarith only [mul_le_mul_of_nonneg_left h4 (show 0 ≤ 2*(φ 0)^2*(p 1)^2 by positivity)]
  have hA0 : 0 ≤ 384/((p 2)^2*d^4) := by positivity
  have hB0 : 0 ≤ 8*φ 0*p 1/d^3 := by positivity
  have hC0 : 0 ≤ 16*(φ 0)^2*(p 1)^2/d^4 := by positivity
  rcases lt_or_gt_of_ne hi with hi'|hi'
  · have h := UnivariateML.RBEMG.gauss_bound_if_left x (p 0) hi' hp.2 hp.1
    simp only [Fin.prod_univ_two] at h
    change density p (x 0)*density p (x 1) ≤ _ at h
    have hd' : p 0-x i = d := by dsimp [d]; rw [abs_of_neg (sub_neg.mpr hi')]; ring
    rw [hd'] at h
    have h' : density p (x 0)*density p (x 1) ≤ 2*(φ 0)^2*((p 1)⁻¹)^2*exp (-(z^2/2)) := by
      refine h.trans ?_
      nlinarith [mul_nonneg (mul_nonneg (sq_nonneg (φ 0)) (sq_nonneg ((p 1)⁻¹))) (exp_pos (-(z^2/2))).le]
    linarith [h'.trans hC]
  · have h := UnivariateML.RBEMG.joint_collapse_bound x (p 0) hi' hp.2 hp.1
    dsimp only at h
    simp only [Fin.prod_univ_two] at h
    change density p (x 0)*density p (x 1) ≤ _ at h
    have hd' : x i-p 0 = d := by dsimp [d]; rw [abs_of_pos (sub_pos.mpr hi')]
    rw [hd'] at h
    refine h.trans (max_le ?_ (max_le ?_ ?_))
    · linarith [hA]
    · norm_num only [Nat.reduceSub,Nat.reduceAdd,pow_one]
      linarith [hB]
    · linarith [hC]

theorem density_peak_rate {p : Parameter} (hp : p ∈ domain) (x : ℝ) : density p x ≤ p 2 :=
  (UnivariateML.SkewLSEMG.exponential_peak hp.2 hp.1).le
theorem density_peak_scale {p : Parameter} (hp : p ∈ domain) (x : ℝ) : density p x ≤ φ 0/p 1 :=
  (UnivariateML.SkewLSEMG.gaussian_peak_strict hp.2 hp.1).le

theorem law_noAtoms (p : Parameter) : NullSingletonClass (law p) := by
  rw [law]
  exact ⟨fun x ↦ (withDensity_absolutelyContinuous _ _) (measure_singleton x)⟩

private noncomputable def spike (t : ℝ) : ℝ := max 0 (-Real.log t)

private theorem measurable_spike : Measurable spike := by
  unfold spike
  fun_prop

private theorem integrable_spike : Integrable spike volume := by
  have hi : IntegrableOn (fun t : ℝ ↦ Real.log t) (Icc (-1) 1) volume :=
    (intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num)).mp
      intervalIntegral.intervalIntegrable_log'
  have h : IntegrableOn spike (Icc (-1) 1) volume := by
    refine hi.norm.mono' measurable_spike.aestronglyMeasurable (ae_of_all _ fun t ↦ ?_)
    rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg (le_max_left _ _)]
    exact max_le (abs_nonneg _) (neg_le_abs _)
  apply (integrable_indicator_iff measurableSet_Icc).mpr h |>.congr
  refine ae_of_all _ fun t ↦ ?_
  by_cases ht : t ∈ Icc (-1 : ℝ) 1
  · exact indicator_of_mem ht _
  rw [indicator_of_notMem ht]
  have ht' : 1 ≤ |t| := by
    by_contra! hh
    exact ht ⟨(abs_lt.mp hh).1.le, (abs_lt.mp hh).2.le⟩
  unfold spike
  rw [← Real.log_abs]
  exact (max_eq_left (neg_nonpos.mpr (Real.log_nonneg ht'))).symm

private theorem integrable_spike_prod {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x : ℝ × ℝ ↦ spike (x.2 - x.1)) ((law p).prod (law p)) := by
  letI := law_probability hp
  let f := density p
  let K := p 2
  have hK (x : ℝ) : f x ≤ K := density_peak_rate hp x
  have htranslate (x : ℝ) : Integrable (fun y ↦ K * spike (y - x)) :=
    (integrable_spike.comp_sub_right x).const_mul K
  have hsp (t : ℝ) : 0 ≤ spike t := le_max_left _ _
  have hdom (x y : ℝ) : ‖f y * spike (y - x)‖ ≤ K * spike (y - x) := by
    rw [Real.norm_of_nonneg (mul_nonneg (density_pos hp y).le (hsp _))]
    exact mul_le_mul_of_nonneg_right (hK y) (le_max_left _ _)
  have hwi (x : ℝ) : Integrable (fun y ↦ f y * spike (y - x)) :=
    (htranslate x).mono' ((density_continuous p).measurable.mul
      (measurable_spike.comp (measurable_id.sub_const x))).aestronglyMeasurable
      (ae_of_all _ (hdom x))
  have hfi (x : ℝ) : Integrable (fun y ↦ spike (y - x)) (law p) := by
    rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous p).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [f,ENNReal.toReal_ofReal (density_pos hp _).le,smul_eq_mul] using hwi x
  have hm : Measurable (fun x : ℝ × ℝ ↦ spike (x.2 - x.1)) :=
    measurable_spike.comp (measurable_snd.sub measurable_fst)
  refine (integrable_prod_iff hm.aestronglyMeasurable).mpr ⟨ae_of_all _ hfi, ?_⟩
  refine (integrable_const (K * ∫ y, spike y)).mono'
    hm.aestronglyMeasurable.norm.integral_prod_right' (ae_of_all _ fun x ↦ ?_)
  have he (y : ℝ) : ‖spike (y - x)‖ = spike (y - x) :=
    Real.norm_of_nonneg (le_max_left _ _)
  simp_rw [he]
  rw [Real.norm_of_nonneg (integral_nonneg fun y ↦ hsp (y - x)), law_integral hp]
  calc
    _ ≤ ∫ y, K * spike (y - x) := integral_mono (hwi x) (htranslate x) fun y ↦
      mul_le_mul_of_nonneg_right (hK y) (le_max_left _ _)
    _ = _ := by rw [integral_const_mul, integral_sub_right_eq_self]

private noncomputable def pairUpper (x : Fin 2 → ℝ) : ℝ :=
  log (4*pairConst)+2*spike (x 1-x 0)

private theorem integrable_pairUpper {p : Parameter} (hp : p ∈ domain) :
    Integrable pairUpper (Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_probability hp
  have h := (integrable_const (log (4*pairConst))).add ((integrable_spike_prod hp).const_mul 2)
  exact (measurePreserving_finTwoArrow (law p)).integrable_comp_of_integrable h

private theorem ae_pair_ne {p : Parameter} (hp : p ∈ domain) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), x 0 ≠ x 1 := by
  letI := law_probability hp
  let _ := law_noAtoms p
  have he : ∀ᵐ x ∂(law p).prod (law p), x.1 ≠ x.2 := by
    have hm : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
      (measurableSet_eq_fun (measurable_fst : Measurable (Prod.fst : ℝ × ℝ → ℝ))
        measurable_snd).compl
    exact (Measure.ae_prod_iff_ae_ae hm).mpr (ae_of_all _ fun a ↦ by
      simpa [eq_comm] using (law p).ae_ne a)
  have h := MeasureTheory.measurePreserving_finTwoArrow (law p)
  apply ae_of_ae_map (p := fun x : ℝ × ℝ ↦ x.1 ≠ x.2) h.measurable.aemeasurable
  rwa [h.map_eq]

private theorem ae_pair_avoid {p : Parameter} (hp : p ∈ domain) (a : ℝ) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), x 0 ≠ a ∧ x 1 ≠ a := by
  letI := law_probability hp
  let _ := law_noAtoms p
  have h (i : Fin 2) : ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), x i ≠ a := by
    have hp' := measurePreserving_eval (fun _ : Fin 2 ↦ law p) i
    exact ae_of_ae_map (p := fun y ↦ y ≠ a) hp'.measurable.aemeasurable
      (hp'.map_eq.symm ▸ (law p).ae_ne a)
  exact (h 0).and (h 1)

private theorem pair_measurable (w : Parameter) :
    Measurable (fun x : Fin 2 → ℝ ↦ finLogLikelihood logDensity x w) :=
  Finset.measurable_fun_sum _ fun i _ ↦ (logDensity_measurable w).comp (measurable_pi_apply i)

private theorem pair_continuousOn (x : Fin 2 → ℝ) :
    ContinuousOn (finLogLikelihood logDensity x) domain :=
  continuousOn_finsetSum _ fun i _ ↦ logDensity_continuousOn (x i)

private theorem pair_integrable {p : Parameter} (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain) :
    Integrable (fun x : Fin 2 → ℝ ↦ finLogLikelihood logDensity x w)
      (Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_probability hp
  exact integrable_finsetSum _ fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 2 ↦ law p) i).integrable_comp_of_integrable
      (integrable_logDensity hp hw)

private theorem pair_integral {p : Parameter} (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain) :
    (∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x w ∂(Measure.pi fun _ : Fin 2 ↦ law p)) =
      2 * ∫ x, logDensity x w ∂law p := by
  letI := law_probability hp
  unfold finLogLikelihood
  rw [integral_finsetSum _ (f := fun i (x : Fin 2 → ℝ) ↦ logDensity (x i) w) (fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 2 ↦ law p) i).integrable_comp_of_integrable
      (integrable_logDensity hp hw))]
  have he (i : Fin 2) : (∫ x : Fin 2 → ℝ, logDensity (x i) w
      ∂(Measure.pi fun _ : Fin 2 ↦ law p)) = ∫ x, logDensity x w ∂law p := by
    let h := measurePreserving_eval (fun _ : Fin 2 ↦ law p) i
    have hh := integral_map (μ := Measure.pi fun _ : Fin 2 ↦ law p)
      (φ := Function.eval i) (f := fun x ↦ logDensity x w) h.measurable.aemeasurable
      (logDensity_measurable w).aestronglyMeasurable
    rw [h.map_eq] at hh
    exact hh.symm
  simp only [he, Fin.sum_univ_two, two_mul]

noncomputable def normalDensity (m s x : ℝ) := φ ((x-m)/s)/s

theorem normalDensity_pos (m : ℝ) {s : ℝ} (hs : 0 < s) (x : ℝ) : 0 < normalDensity m s x :=
  div_pos (phi_pos _) hs

theorem normalDensity_continuous (m s : ℝ) : Continuous (normalDensity m s) := by
  unfold normalDensity
  exact ((continuous_iff_continuousAt.mpr fun z ↦ (phi_hasDerivAt z).continuousAt).comp
    (by fun_prop)).div_const _

theorem normalDensity_integrable (m : ℝ) {s : ℝ} (hs : 0 < s) :
    Integrable (normalDensity m s) := by
  have h := (integrable_comp_div_iff φ hs.ne').mpr phi_integrable
  unfold normalDensity
  exact (h.comp_sub_right m).div_const s

theorem normalDensity_normalized (m : ℝ) {s : ℝ} (hs : 0 < s) :
    ∫ x, normalDensity m s x = 1 := by
  unfold normalDensity
  rw [integral_div,show (∫ x : ℝ, φ ((x-m)/s)) = ∫ x : ℝ, φ (x/s) from
    integral_sub_right_eq_self (fun x : ℝ ↦ φ (x/s)) m,Measure.integral_comp_div,
    abs_of_pos hs,smul_eq_mul,show (∫ x, φ x) = 1 from integral_gaussianPDFReal_eq_one _ one_ne_zero,
    mul_one,div_self hs.ne']

theorem normal_logDensity_formula (m : ℝ) {s : ℝ} (hs : 0 < s) (x : ℝ) :
    log (normalDensity m s x) = log (φ 0/s)-(x-m)^2/(2*s^2) := by
  unfold normalDensity
  rw [show φ ((x-m)/s) = φ 0*exp (-(((x-m)/s)^2/2)) by simp [phi_formula],
    log_div (mul_ne_zero (phi_pos 0).ne' (exp_ne_zero _)) hs.ne',
    log_mul (phi_pos 0).ne' (exp_ne_zero _),log_exp,log_div (phi_pos 0).ne' hs.ne']
  ring

theorem normal_logDensity_integrable {p : Parameter} (hp : p ∈ domain) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    Integrable (fun x ↦ log (normalDensity m s x)) (law p) := by
  letI := law_probability hp
  have h1 : Integrable (fun x : ℝ ↦ x) (law p) := (law_moment hp 1).mono'
    measurable_id.aestronglyMeasurable (ae_of_all _ fun x ↦ by simp)
  have h2 : Integrable (fun x : ℝ ↦ x^2) (law p) := by simpa [sq_abs] using law_moment hp 2
  have hh : Integrable (fun x : ℝ ↦ (x-m)^2) (law p) := by
    apply ((h2.sub (h1.const_mul (2*m))).add (integrable_const (m^2))).congr
    exact ae_of_all _ fun x ↦ by simp [Pi.sub_apply,Pi.add_apply]; ring
  simp_rw [normal_logDensity_formula m hs]
  exact (integrable_const _).sub (hh.div_const _)

theorem not_normal {p : Parameter} (hp : p ∈ domain) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    ∃ x, density p x ≠ normalDensity m s x := by
  by_contra! h
  let M := p 0+p 2*(p 1)^2
  let A := 1/(2*s^2)
  let B := -p 2+(M-m)/s^2
  let C := intercept p-p 2*M-log (φ 0/s)+(M-m)^2/(2*s^2)
  have hh (x : ℝ) (hx : 0 ≤ x) : |A*x^2+B*x+C| ≤ -log (1/2) := by
    have he := congrArg log (h (x+M))
    change logDensity (x+M) p = log (normalDensity m s (x+M)) at he
    rw [logDensity_formula hp,normal_logDensity_formula m hs] at he
    let z := (x+M-p 0)/p 1-p 2*p 1
    have hz : 0 ≤ z := by
      have hz' : z=x/p 1 := by dsimp [z,M]; field_simp [hp.1.ne']; ring
      rw [hz']
      exact div_nonneg hx hp.1.le
    have hl : log (1/2) ≤ log (Φ z) := Real.log_le_log (by norm_num) (by rw [← cdf_zero]; exact cdf_strictMono.monotone hz)
    have hu : log (Φ z) ≤ 0 := log_nonpos (cdf_pos z).le (cdf_lt_one z).le
    have hep : A*x^2+B*x+C = -log (Φ z) := by
      dsimp [A,B,C,intercept,z]
      ring_nf at he ⊢
      linarith
    rw [hep,abs_of_nonneg (neg_nonneg.mpr hu)]
    linarith
  have ha := (Foldnorm.bounded_quadratic_coefficients hh).1
  exact (div_pos one_pos (by positivity : 0 < 2*s^2)).ne' ha

theorem normal_expected_gap {p : Parameter} (hp : p ∈ domain) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    (∫ x, log (normalDensity m s x) ∂law p) < ∫ x, logDensity x p ∂law p :=
  strict_kl hp (normalDensity_pos m hs) (normalDensity_continuous m s) (normalDensity_integrable m hs)
    (normalDensity_normalized m hs) (normal_logDensity_integrable hp m hs) (not_normal hp m hs)

def compactify (p : Parameter) : Fin 3 → EReal := fun i ↦ (p i : EReal)

theorem compactify_isOpenEmbedding : IsOpenEmbedding compactify :=
  (IsOpenEmbedding.piMap fun _ : Fin 3 ↦ EReal.isOpenEmbedding_coe).comp
    (PiLp.homeomorph 2 (fun _ : Fin 3 ↦ ℝ)).isOpenEmbedding

noncomputable def boundaryFilter (z : Fin 3 → EReal) : Filter Parameter :=
  comap compactify (𝓝 z) ⊓ 𝓟 domain

theorem eventually_domain (z : Fin 3 → EReal) : ∀ᶠ p in boundaryFilter z, p ∈ domain :=
  by exact Filter.mem_of_superset (mem_inf_iff.mpr ⟨univ,univ_mem,domain,mem_principal_self _,by simp⟩) fun _ h ↦ h

theorem coordinate_tendsto (z : Fin 3 → EReal) (i : Fin 3) :
    Tendsto (fun p : Parameter ↦ (p i:EReal)) (boundaryFilter z) (𝓝 (z i)) := by
  have h : Tendsto compactify (boundaryFilter z) (𝓝 z) := tendsto_comap.mono_left inf_le_left
  exact (show Continuous (fun z : Fin 3 → EReal ↦ z i) from continuous_apply i).continuousAt.tendsto.comp h

theorem coordinate_finite (z : Fin 3 → EReal) (i : Fin 3) (r : ℝ) (hr : z i = (r:EReal)) :
    Tendsto (fun p : Parameter ↦ p i) (boundaryFilter z) (𝓝 r) := by
  apply EReal.isOpenEmbedding_coe.isEmbedding.tendsto_nhds_iff.mpr
  simpa only [Function.comp_def,hr] using coordinate_tendsto z i

theorem coordinate_top (z : Fin 3 → EReal) (i : Fin 3) (hr : z i = ⊤) :
    Tendsto (fun p : Parameter ↦ p i) (boundaryFilter z) atTop := by
  apply EReal.tendsto_coe_nhds_top_iff.mp
  rw [← hr]
  exact coordinate_tendsto z i

theorem coordinate_bot (z : Fin 3 → EReal) (i : Fin 3) (hr : z i = ⊥) :
    Tendsto (fun p : Parameter ↦ p i) (boundaryFilter z) atBot := by
  apply EReal.tendsto_coe_nhds_bot_iff.mp
  rw [← hr]
  exact coordinate_tendsto z i

theorem boundary_nhds {z : Fin 3 → EReal} {P : Parameter → Prop}
    (h : ∀ᶠ q in boundaryFilter z, P q) :
    ∃ W ∈ 𝓝 z, ∀ q ∈ domain ∩ compactify ⁻¹' W, P q := by
  obtain ⟨V,hV,S,hS,hEq⟩ := mem_inf_iff.mp h
  obtain ⟨W,hW,hWV⟩ := mem_comap.mp hV
  refine ⟨W,hW,fun q hq ↦ ?_⟩
  have hqV := hWV hq.2
  have hqS := (mem_principal.mp hS) hq.1
  have hmem : q ∈ V ∩ S := ⟨hqV,hqS⟩
  rw [← hEq] at hmem
  exact hmem

theorem normal_joint_limit {α : Type*} {l : Filter α} {p : α → Parameter} {m s : ℝ}
    (hp : ∀ᶠ a in l, p a ∈ domain) (hm : Tendsto (fun a ↦ p a 0) l (𝓝 m))
    (hs : Tendsto (fun a ↦ p a 1) l (𝓝 s)) (hs0 : 0 < s)
    (hr : Tendsto (fun a ↦ p a 2) l atTop) (x : ℝ) :
    Tendsto (fun a ↦ density (p a) x) l (𝓝 (normalDensity m s x)) := by
  let y (a : α) := (x-p a 0)/p a 1
  let u (a : α) := p a 2*p a 1-y a
  have hy : Tendsto y l (𝓝 ((x-m)/s)) :=
    (tendsto_const_nhds.sub hm).div hs hs0.ne'
  have he : Tendsto (fun a ↦ (p a 2)⁻¹) l (𝓝 0) := tendsto_inv_atTop_zero.comp hr
  have hv : Tendsto (fun a ↦ p a 1-y a*(p a 2)⁻¹) l (𝓝 s) := by
    simpa using hs.sub (hy.mul he)
  have hu : Tendsto u l atTop := by
    have hmul : Tendsto (fun a ↦ p a 2*(p a 1-y a*(p a 2)⁻¹)) l atTop :=
      hr.atTop_mul_pos hs0 hv
    apply hmul.congr'
    filter_upwards [hp] with a ha
    dsimp [u]
    field_simp [ha.2.ne']
  have hM := mills.comp hu
  have hG := Real.continuous_exp.continuousAt.tendsto.comp ((hy.pow 2).div_const 2).neg
  have hI : Tendsto (fun a ↦ (p a 1-y a*(p a 2)⁻¹)⁻¹) l (𝓝 s⁻¹) :=
    hv.inv₀ hs0.ne'
  have hh := (hG.mul hI).mul hM
  have heq : exp (-(((x-m)/s)^2/2))*s⁻¹*(1/sqrt (2*π)) = normalDensity m s x := by
    rw [normalDensity,phi_formula]
    ring
  rw [heq] at hh
  apply hh.congr'
  filter_upwards [hp,hu.eventually_gt_atTop 0] with a ha hua
  have hy0 : p a 1 ≠ 0 := ha.1.ne'
  have hr0 : p a 2 ≠ 0 := ha.2.ne'
  have hvu : p a 1-y a*(p a 2)⁻¹ = u a/(p a 2) := by dsimp [u]; field_simp [hr0]
  simp only [Function.comp_apply]
  change exp (-((y a)^2/2))*(p a 1-y a*(p a 2)⁻¹)⁻¹*
    (u a*exp ((u a)^2/2)*Φ (-u a)) = density (p a) x
  rw [hvu,inv_div]
  unfold density UnivariateML.SkewLSEMG.density
  have harg : -u a=(x-p a 0)/p a 1-p a 2*p a 1 := by dsimp [u,y]; ring
  rw [harg]
  have hE : -(y a)^2/2+(u a)^2/2=(p a 2*p a 1)^2/2-p a 2*(x-p a 0) := by
    dsimp [u,y]
    field_simp [hy0]
    ring
  rw [← hE,exp_add]
  field_simp [hua.ne']

theorem pairLog_le_of_product {p : Parameter} (hp : p ∈ domain) (x : Fin 2 → ℝ) {C : ℝ}
    (h : density p (x 0)*density p (x 1) ≤ exp C) :
    finLogLikelihood logDensity x p ≤ C := by
  simp only [finLogLikelihood,Fin.sum_univ_two,logDensity]
  rw [← log_mul (density_pos hp _).ne' (density_pos hp _).ne']
  exact (log_le_log (mul_pos (density_pos hp _) (density_pos hp _)) h).trans_eq (log_exp _)

theorem pair_zero_to_floor {z : Fin 3 → EReal} (x : Fin 2 → ℝ)
    (h : Tendsto (fun p ↦ density p (x 0)*density p (x 1)) (boundaryFilter z) (𝓝 0))
    (C : ℝ) :
    ∃ W ∈ 𝓝 z, ∀ p ∈ domain ∩ compactify ⁻¹' W, finLogLikelihood logDensity x p ≤ C := by
  apply boundary_nhds
  filter_upwards [h.eventually_lt_const (exp_pos C),eventually_domain z] with p h hp
  exact pairLog_le_of_product hp x h.le

private theorem pair_upper_bound {p : Parameter} (hp : p ∈ domain) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ w ∈ domain,
      finLogLikelihood logDensity x w ≤ pairUpper x := by
  filter_upwards [ae_pair_ne hp] with x hx w hw
  have h := pair_bound hw x hx
  have hlog := log_le_log (mul_pos (density_pos hw _) (density_pos hw _)) h
  rw [log_mul (density_pos hw _).ne' (density_pos hw _).ne',
    log_div (mul_ne_zero (by norm_num) pairConst_pos.ne')
      (pow_ne_zero _ (abs_pos.mpr (sub_ne_zero.mpr hx.symm)).ne'),
    log_pow,log_abs] at hlog
  unfold pairUpper spike finLogLikelihood logDensity
  simp only [Fin.sum_univ_two]
  norm_num at hlog
  linarith [le_max_right (0:ℝ) (-log (x 1-x 0))]

theorem pair_zero_location {z : Fin 3 → EReal}
    (hm : z 0 = ⊤ ∨ z 0 = ⊥) (x : Fin 2 → ℝ) :
    Tendsto (fun p ↦ density p (x 0)*density p (x 1)) (boundaryFilter z) (𝓝 0) := by
  have h : Tendsto (fun p : Parameter ↦ |x 0-p 0|) (boundaryFilter z) atTop := by
    rcases hm with hm|hm
    · have h := tendsto_atTop_add_const_right _ (-(x 0)) (coordinate_top z 0 hm)
      apply (tendsto_abs_atTop_atTop.comp h).congr
      intro p
      simp only [Function.comp_apply]
      rw [← sub_eq_add_neg,abs_sub_comm]
    · have h := tendsto_atTop_add_const_right _ (x 0) (tendsto_neg_atBot_atTop.comp (coordinate_bot z 0 hm))
      apply (tendsto_abs_atTop_atTop.comp h).congr
      intro p
      simp [Function.comp_apply,sub_eq_add_neg,add_comm]
  have hi := tendsto_inv_atTop_zero.comp (h.atTop_pow₀ (by decide : (2:ℕ) ≠ 0))
  have ht := hi.const_mul pairConst
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun p : Parameter ↦ pairConst/(|x 0-p 0|)^2) (boundaryFilter z) (𝓝 0) by
      simpa [div_eq_mul_inv,Function.comp_def] using ht)
  · filter_upwards [eventually_domain z] with p hp
    exact mul_nonneg (density_pos hp _).le (density_pos hp _).le
  · filter_upwards [eventually_domain z,h.eventually_gt_atTop 0] with p hp hpos
    exact far_pair_bound hp x 0 (sub_ne_zero.mp (abs_pos.mp hpos))

theorem pair_zero_scale {z : Fin 3 → EReal} (hs : z 1 = ⊤) (x : Fin 2 → ℝ) :
    Tendsto (fun p ↦ density p (x 0)*density p (x 1)) (boundaryFilter z) (𝓝 0) := by
  have ht := (tendsto_inv_atTop_zero.comp (coordinate_top z 1 hs)).const_mul (φ 0)
  have hh := ht.pow 2
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun p : Parameter ↦ (φ 0/p 1)^2) (boundaryFilter z) (𝓝 0) by
      simpa [div_eq_mul_inv,Function.comp_def] using hh)
  · filter_upwards [eventually_domain z] with p hp
    exact mul_nonneg (density_pos hp _).le (density_pos hp _).le
  · filter_upwards [eventually_domain z] with p hp
    simpa [pow_two] using mul_le_mul (density_peak_scale hp (x 0)) (density_peak_scale hp (x 1))
      (density_pos hp _).le (div_nonneg (phi_pos 0).le hp.1.le)

theorem pair_zero_rate {z : Fin 3 → EReal} (hr : z 2 = 0) (x : Fin 2 → ℝ) :
    Tendsto (fun p ↦ density p (x 0)*density p (x 1)) (boundaryFilter z) (𝓝 0) := by
  have h := (coordinate_finite z 2 0 (by simpa using hr)).pow 2
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun p : Parameter ↦ (p 2)^2) (boundaryFilter z) (𝓝 0) by simpa using h)
  · filter_upwards [eventually_domain z] with p hp
    exact mul_nonneg (density_pos hp _).le (density_pos hp _).le
  · filter_upwards [eventually_domain z] with p hp
    simpa [pow_two] using mul_le_mul (density_peak_rate hp (x 0)) (density_peak_rate hp (x 1))
      (density_pos hp _).le hp.2.le

theorem pair_zero_collapse {z : Fin 3 → EReal} {m : ℝ}
    (hm : z 0 = (m:EReal)) (hs : z 1 = 0) (hr : z 2 = ⊤)
    (x : Fin 2 → ℝ) (hx : x 0 ≠ m) :
    Tendsto (fun p ↦ density p (x 0)*density p (x 1)) (boundaryFilter z) (𝓝 0) := by
  have hd : Tendsto (fun p : Parameter ↦ |x 0-p 0|) (boundaryFilter z) (𝓝 |x 0-m|) :=
    (tendsto_const_nhds.sub (coordinate_finite z 0 m hm)).abs
  have hd0 : 0 < |x 0-m| := abs_pos.mpr (sub_ne_zero.mpr hx)
  have hR := (tendsto_inv_atTop_zero.comp (coordinate_top z 2 hr)).pow 2
  have hS := coordinate_finite z 1 0 (by simpa using hs)
  have hA : Tendsto (fun p : Parameter ↦ 384*(p 2)⁻¹^2/(|x 0-p 0|)^4) (boundaryFilter z) (𝓝 0) := by
    have h := (hR.const_mul (384:ℝ)).div (hd.pow 4) (pow_ne_zero _ hd0.ne')
    simp only [mul_zero,zero_div,zero_pow (by decide : (2:ℕ) ≠ 0)] at h
    exact h.congr (fun p ↦ rfl)
  have hB : Tendsto (fun p : Parameter ↦ 8*φ 0*p 1/(|x 0-p 0|)^3) (boundaryFilter z) (𝓝 0) := by
    have h := (hS.const_mul (8*φ 0)).div (hd.pow 3) (pow_ne_zero _ hd0.ne')
    simp only [mul_zero,zero_div] at h
    exact h.congr (fun p ↦ rfl)
  have hC : Tendsto (fun p : Parameter ↦ 16*(φ 0)^2*(p 1)^2/(|x 0-p 0|)^4) (boundaryFilter z) (𝓝 0) := by
    have h := ((hS.pow 2).const_mul (16*(φ 0)^2)).div (hd.pow 4) (pow_ne_zero _ hd0.ne')
    simp only [mul_zero,zero_div,zero_pow (by decide : (2:ℕ) ≠ 0)] at h
    exact h.congr (fun p ↦ rfl)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun p : Parameter ↦ 384*(p 2)⁻¹^2/(|x 0-p 0|)^4+
      8*φ 0*p 1/(|x 0-p 0|)^3+16*(φ 0)^2*(p 1)^2/(|x 0-p 0|)^4) (boundaryFilter z) (𝓝 0) by
      simpa using (hA.add hB).add hC)
  · filter_upwards [eventually_domain z] with p hp
    exact mul_nonneg (density_pos hp _).le (density_pos hp _).le
  · filter_upwards [eventually_domain z,hd.eventually_const_lt hd0] with p hp hpos
    have h := far_pair_collapse_bound hp x 0 (sub_ne_zero.mp (abs_pos.mp hpos))
    convert h using 1 <;> field_simp [hp.2.ne',(abs_pos.mp hpos)] <;> ring

theorem law_Iio_pos {p : Parameter} (hp : p ∈ domain) (m : ℝ) : 0 < law p (Iio m) := by
  rw [law,withDensity_apply _ measurableSet_Iio,setLIntegral_pos_iff (density_continuous p).measurable.ennreal_ofReal]
  have he : Function.support (fun x ↦ ENNReal.ofReal (density p x)) = univ := by
    ext x
    simp [(ENNReal.ofReal_pos.mpr (density_pos hp x)).ne']
  rw [he,univ_inter]
  exact Measure.measure_Iio_pos volume m

theorem exponential_left_zero {z : Fin 3 → EReal} {m r : ℝ}
    (hm : z 0 = (m:EReal)) (hs : z 1 = 0) (hr : z 2 = (r:EReal))
    (x : Fin 2 → ℝ) (hx : x 0 < m) :
    Tendsto (fun p ↦ density p (x 0)*density p (x 1)) (boundaryFilter z) (𝓝 0) := by
  have hm' := coordinate_finite z 0 m hm
  have hs' := coordinate_finite z 1 0 (by simpa using hs)
  have hr' := coordinate_finite z 2 r hr
  have hd := hm'.const_sub (x 0)
  have hd0 : x 0-m ≠ 0 := sub_ne_zero.mpr hx.ne
  have htop : Tendsto (fun p : Parameter ↦ 2*φ 0*p 1*p 2/(x 0-p 0)^2) (boundaryFilter z) (𝓝 0) := by
    have h := ((hs'.const_mul (2*φ 0)).mul hr').div (hd.pow 2) (pow_ne_zero _ hd0)
    simp only [mul_zero,zero_mul,zero_div] at h
    exact h.congr (fun _ ↦ rfl)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htop
  · filter_upwards [eventually_domain z] with p hp
    exact mul_nonneg (density_pos hp _).le (density_pos hp _).le
  · filter_upwards [eventually_domain z,hm'.eventually_const_lt hx] with p hp hpx
    have h := density_gaussian_bound hp hpx.le
    let u := (x 0-p 0)/p 1
    have h2 := gaussian_pow2 u
    have hphi := phi_pos 0
    have h' : normalDensity (p 0) (p 1) (x 0) ≤ 2*φ 0*p 1/(x 0-p 0)^2 := by
      apply (le_div_iff₀ (sq_pos_of_ne_zero (sub_ne_zero.mpr hpx.ne))).mpr -- replaced
      unfold normalDensity
      rw [show φ ((x 0-p 0)/p 1) = φ 0*exp (-(u^2/2)) by simp [u,phi_formula]]
      have he : φ 0*exp (-(u^2/2))/p 1*(x 0-p 0)^2 = φ 0*p 1*(u^2*exp (-(u^2/2))) := by
        dsimp [u]; field_simp [hp.1.ne']
      rw [he]
      nlinarith only [mul_le_mul_of_nonneg_left h2 (mul_nonneg hphi.le hp.1.le)]
    have h'' := mul_le_mul (h.trans h') (density_peak_rate hp (x 1)) (density_pos hp _).le
      (show 0 ≤ 2*φ 0*p 1/(x 0-p 0)^2 by have h := hp.1; positivity)
    convert h'' using 1 <;> ring

private theorem normal_pair_envelope {p : Parameter} (hp : p ∈ domain) {z : Fin 3 → EReal}
    {m s : ℝ} (hm : z 0 = (m:EReal)) (hs : z 1 = (s:EReal)) (hs0 : 0 < s)
    (hr : z 2 = ⊤) :
    ∃ (U : Set (Fin 3 → EReal)) (g : (Fin 2 → ℝ) → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin 2 ↦ law p) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ w ∈ domain ∩ compactify ⁻¹' U,
        finLogLikelihood logDensity x w ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
        ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_probability hp
  let g (x : Fin 2 → ℝ) := log (normalDensity m s (x 0))+log (normalDensity m s (x 1))
  have hlog : Measurable (fun x ↦ log (normalDensity m s x)) :=
    ((normalDensity_continuous m s).log fun x ↦ (normalDensity_pos m hs0 x).ne').measurable
  have hg : Measurable g := (hlog.comp (measurable_pi_apply 0)).add (hlog.comp (measurable_pi_apply 1))
  have hi (i : Fin 2) : Integrable (fun x : Fin 2 → ℝ ↦ log (normalDensity m s (x i))) (Measure.pi fun _ : Fin 2 ↦ law p) :=
    (measurePreserving_eval (fun _ : Fin 2 ↦ law p) i).integrable_comp_of_integrable
    (normal_logDensity_integrable hp m hs0)
  have hgint : Integrable g (Measure.pi fun _ : Fin 2 ↦ law p) := (hi 0).add (hi 1)
  have hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
      ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
    unfold g
    rw [integral_add (hi 0) (hi 1),pair_integral hp hp]
    have he (i : Fin 2) : (∫ x : Fin 2 → ℝ, log (normalDensity m s (x i)) ∂(Measure.pi fun _ : Fin 2 ↦ law p)) =
        ∫ x, log (normalDensity m s x) ∂law p := by
      let h := measurePreserving_eval (fun _ : Fin 2 ↦ law p) i
      have hh := integral_map (μ := Measure.pi fun _ : Fin 2 ↦ law p)
        (φ := Function.eval i) (f := fun x ↦ log (normalDensity m s x)) h.measurable.aemeasurable
        hlog.aestronglyMeasurable
      rw [h.map_eq] at hh
      exact hh.symm
    rw [he 0,he 1]
    linarith [normal_expected_gap hp m hs0]
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn hg hgint (integrable_pairUpper hp) (pair_upper_bound hp) _ hgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  have h (i : Fin 2) := (continuousAt_log (normalDensity_pos m hs0 (x i)).ne').tendsto.comp
    (normal_joint_limit (eventually_domain z) (coordinate_finite z 0 m hm)
      (coordinate_finite z 1 s hs) hs0 (coordinate_top z 2 hr) (x i))
  have h' := (h 0).add (h 1)
  apply boundary_nhds
  filter_upwards [h'.eventually_lt_const (lt_add_of_pos_right (g x) hε)] with w hw
  simpa [finLogLikelihood,Fin.sum_univ_two,logDensity,g,Function.comp_apply] using hw.le

private theorem exponential_pair_envelope {p : Parameter} (hp : p ∈ domain) {z : Fin 3 → EReal}
    {m r : ℝ} (hm : z 0 = (m:EReal)) (hs : z 1 = 0)
    (hr : z 2 = (r:EReal)) (hr0 : 0 < r) :
    ∃ (U : Set (Fin 3 → EReal)) (g : (Fin 2 → ℝ) → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin 2 ↦ law p) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ w ∈ domain ∩ compactify ⁻¹' U,
        finLogLikelihood logDensity x w ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
        ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_probability hp
  let ν := Measure.pi fun _ : Fin 2 ↦ law p
  let A : Set (Fin 2 → ℝ) := {x | x 0 < m}
  have hA : MeasurableSet A := measurableSet_lt (measurable_pi_apply 0) measurable_const
  have hprob : 0 < ν.real A := by
    have h := (measurePreserving_eval (fun _ : Fin 2 ↦ law p) 0).measure_preimage
      (measurableSet_Iio : MeasurableSet (Iio m)).nullMeasurableSet
    change ν A = law p (Iio m) at h
    rw [measureReal_def,h]
    exact ENNReal.toReal_pos (law_Iio_pos hp m).ne' (measure_ne_top _ _)
  let C := 2*log (r+1)
  let target := ∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x p ∂ν
  let D := (|C|+|target|+1)/(ν.real A)
  have hD : 0 < D := by dsimp [D]; positivity
  let floor (x : Fin 2 → ℝ) := C-D*A.indicator (fun _ ↦ (1:ℝ)) x
  have hf : Measurable floor := measurable_const.sub (measurable_const.mul (measurable_const.indicator hA))
  have hi := (integrable_const (1:ℝ) (μ := ν)).indicator hA
  have hfi : Integrable floor ν := (integrable_const C).sub (hi.const_mul D)
  have hfint : ∫ x, floor x ∂ν = C-D*ν.real A := by
    unfold floor
    rw [integral_sub (integrable_const C) (hi.const_mul D),integral_const,probReal_univ,one_smul,
      integral_const_mul,integral_indicator hA,integral_const,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,
      mul_one,← measureReal_def]
  have hgap : ∫ x, floor x ∂ν < target := by
    rw [hfint]
    have hh : D*ν.real A = |C|+|target|+1 := by dsimp [D]; field_simp [hprob.ne']
    rw [hh]
    linarith [le_abs_self C,neg_abs_le target]
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn hf hfi (integrable_pairUpper hp) (pair_upper_bound hp) _ hgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  by_cases hx : x ∈ A
  · obtain ⟨W,hW,hb⟩ := pair_zero_to_floor x (exponential_left_zero hm hs hr x hx) (floor x)
    exact ⟨W,hW,fun w hw ↦ (hb w hw).trans (le_add_of_nonneg_right hε.le)⟩
  · have hh : floor x = C := by simp [floor,Set.indicator_of_notMem hx]
    apply boundary_nhds
    filter_upwards [eventually_domain z,(coordinate_finite z 2 r hr).eventually_lt_const (lt_add_of_pos_right r zero_lt_one)] with w hw hwr
    have h := mul_le_mul (density_peak_rate hw (x 0)) (density_peak_rate hw (x 1))
      (density_pos hw _).le hw.2.le
    have h' := pow_le_pow_left₀ hw.2.le hwr.le 2
    have hprod : density w (x 0)*density w (x 1) ≤ exp C := by
      unfold C
      rw [show (2:ℝ)*log (r+1) = ((2:ℕ):ℝ)*log (r+1) by norm_num,exp_nat_mul,exp_log (by positivity)]
      exact h.trans (by simpa [pow_two] using h')
    rw [hh]
    exact (pairLog_le_of_product hw x hprod).trans (le_add_of_nonneg_right hε.le)

private theorem zero_pair_envelope {p : Parameter} (hp : p ∈ domain) (z : Fin 3 → EReal)
    (h : ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p),
      ∀ C : ℝ, ∃ W ∈ 𝓝 z, ∀ w ∈ domain ∩ compactify ⁻¹' W, finLogLikelihood logDensity x w ≤ C) :
    ∃ (U : Set (Fin 3 → EReal)) (g : (Fin 2 → ℝ) → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin 2 ↦ law p) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ w ∈ domain ∩ compactify ⁻¹' U,
        finLogLikelihood logDensity x w ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
        ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_probability hp
  let C := (∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p))-1
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn (measurable_const (a := C)) (integrable_const C) (integrable_pairUpper hp)
    (pair_upper_bound hp) _ (by simp [C])
  filter_upwards [h] with x hx ε hε
  obtain ⟨W,hW,hb⟩ := hx C
  exact ⟨W,hW,fun w hw ↦ (hb w hw).trans (le_add_of_nonneg_right hε.le)⟩

theorem blockWald {p : Parameter} (hp : p ∈ domain) :
    BlockWaldCondition (law p) 2 compactify domain p logDensity := by
  refine ⟨fun w _ ↦ logDensity_measurable w,pair_integrable hp hp,?_⟩
  intro z hz
  by_cases hm : z 0 = ⊤ ∨ z 0 = ⊥
  · exact zero_pair_envelope hp z (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_location hm x) C)
  by_cases hs : z 1 = ⊤
  · exact zero_pair_envelope hp z (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_scale hs x) C)
  by_cases hr : z 2 = 0
  · exact zero_pair_envelope hp z (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_rate hr x) C)
  by_cases hneg : z 1 < 0 ∨ z 2 < 0
  · apply zero_pair_envelope hp z
    exact ae_of_all _ fun x C ↦ by
      apply boundary_nhds
      rcases hneg with hneg|hneg
      · filter_upwards [eventually_domain z,(coordinate_tendsto z 1).eventually_lt_const hneg] with w hw hn
        exact False.elim (not_lt_of_ge (EReal.coe_nonneg.mpr hw.1.le) hn)
      · filter_upwards [eventually_domain z,(coordinate_tendsto z 2).eventually_lt_const hneg] with w hw hn
        exact False.elim (not_lt_of_ge (EReal.coe_nonneg.mpr hw.2.le) hn)
  have hm0 : z 0 = ((z 0).toReal:EReal) := (EReal.coe_toReal (not_or.mp hm).1 (not_or.mp hm).2).symm
  have hsnon : 0 ≤ z 1 := le_of_not_gt (not_or.mp hneg).1
  have hrpos : 0 < z 2 := lt_of_le_of_ne (le_of_not_gt (not_or.mp hneg).2) (Ne.symm hr)
  have hs0 : z 1 = ((z 1).toReal:EReal) := (EReal.coe_toReal hs (ne_bot_of_gt ((EReal.bot_lt_coe (0:ℝ)).trans_le hsnon))).symm
  have hsn : 0 ≤ (z 1).toReal := EReal.coe_nonneg.mp (hs0 ▸ hsnon)
  by_cases hrTop : z 2 = ⊤
  · by_cases hsZero : z 1 = 0
    · apply zero_pair_envelope hp z
      filter_upwards [ae_pair_avoid hp (z 0).toReal] with x hx C
      exact pair_zero_to_floor x (pair_zero_collapse hm0 hsZero hrTop x hx.1) C
    · have hspos : 0 < (z 1).toReal := lt_of_le_of_ne hsn (by intro h; apply hsZero; rw [hs0,← h]; rfl)
      exact normal_pair_envelope hp hm0 hs0 hspos hrTop
  · have hr0 : z 2 = ((z 2).toReal:EReal) := (EReal.coe_toReal hrTop (ne_bot_of_gt hrpos)).symm
    have hrp : 0 < (z 2).toReal := EReal.coe_pos.mp (hr0 ▸ hrpos)
    by_cases hsZero : z 1 = 0
    · exact exponential_pair_envelope hp hm0 hsZero hr0 hrp
    · have hspos : 0 < (z 1).toReal := lt_of_le_of_ne hsn (by intro h; apply hsZero; rw [hs0,← h]; rfl)
      let w : Parameter := WithLp.toLp 2 ![(z 0).toReal,(z 1).toReal,(z 2).toReal]
      have he : compactify w = z := by funext i; fin_cases i; exact hm0.symm; exact hs0.symm; exact hr0.symm
      have hw : w ∈ domain := ⟨hspos,hrp⟩
      have hne : w ≠ p := fun h ↦ hz (he.symm.trans (congrArg compactify h))
      have ht := pair_integrable hp hw
      have hgap : (∫ x, finLogLikelihood logDensity x w ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
          ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
        rw [pair_integral hp hw,pair_integral hp hp]
        linarith [integral_logDensity_lt hp hw hne]
      apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
        pair_continuousOn (pair_measurable w) ht (integrable_pairUpper hp) (pair_upper_bound hp) _ hgap
      refine ae_of_all _ fun x ε hε ↦ ?_
      rw [← he]
      have h := (pair_continuousOn x w hw).eventually_lt_const (lt_add_of_pos_right _ hε)
      obtain ⟨V,hV,hv⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp h
      refine ⟨compactify '' V,compactify_isOpenEmbedding.isOpenMap.image_mem_nhds hV,fun v hv' ↦ ?_⟩
      obtain ⟨v',hv'',he'⟩ := hv'.2
      have e := compactify_isOpenEmbedding.injective he'
      exact (hv ⟨e ▸ hv'',hv'.1⟩).le

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p) {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  letI := law_probability hp
  let A := (compactify '' Metric.ball p ε)ᶜ
  have hA : IsCompact A := (compactify_isOpenEmbedding.isOpenMap _ Metric.isOpen_ball).isClosed_compl.isCompact
  have hne (z : A) : (z : Fin 3 → EReal) ≠ compactify p := by
    intro h
    exact z.prop ⟨p,Metric.mem_ball_self hε,h.symm⟩
  have h (z : A) := (blockWald hp).separates _ (hne z)
  choose U g ho hz hm hi hb hg using h
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover U ho (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun i ↦ domain ∩ compactify ⁻¹' U i)
    (fun i _ ↦ excludes_of_block_envelope_block_truth sample (by decide : 0 < 2)
      (logDensity_measurable p) (pair_integrable hp hp) (hm i) (hi i) (hb i) (hg i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro q hq
  have hqA : compactify q ∈ A := by
    intro h
    obtain ⟨t,ht,he⟩ := h
    have h := compactify_isOpenEmbedding.injective he
    rw [h] at ht
    exact (not_lt_of_ge hq.2) ht
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hqA)
  obtain ⟨hif,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hif,hq.1,hiU⟩⟩


end Asymptotics.EMGRegular
end
