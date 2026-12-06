module

public import Asymptotics.Families.NIGBoundaryConfinement
public import UnivariateML.Family.NIG2Mixture
import all UnivariateML.Family.NIG2Mixture

set_option linter.style.header false

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NIGFaces
namespace Asymptotics.NIGContinuationIGLaw

noncomputable def law (h t : ℝ) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (igDensity h t x))

theorem density_nonneg (h t x : ℝ) : 0 ≤ igDensity h t x := by
  unfold igDensity
  split <;> positivity

theorem density_mass {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    (∫⁻ x, ENNReal.ofReal (igDensity h t x))=1 := by
  have H := UnivariateML.NIG2Mixture.mixing_integral
    (sqrt_pos.mpr hh) (sqrt_pos.mpr (show 0<2*t by positivity))
  rw [sq_sqrt hh.le,sq_sqrt (show 0≤2*t by positivity),mul_div_cancel_left₀ t two_ne_zero] at H
  have hi : IntegrableOn (igDensity h t) (Ioi 0) := Integrable.of_integral_ne_zero (by rw [H]; norm_num)
  have he : (Ioi (0:ℝ)).indicator (igDensity h t)=igDensity h t := by
    funext x
    by_cases hx : 0<x
    · exact indicator_of_mem hx _
    · rw [indicator_of_notMem (show x∉Ioi 0 from hx),igDensity,ite_eq_right hx]
  have hi' : Integrable (igDensity h t) := by
    rw [← he]
    exact hi.integrable_indicator measurableSet_Ioi
  have hI : (∫ x,igDensity h t x)=1 := by
    rw [← integral_indicator measurableSet_Ioi] at H
    rwa [he] at H
  rw [← ofReal_integral_eq_lintegral_ofReal hi' (ae_of_all _ (density_nonneg h t)),hI,ENNReal.ofReal_one]

theorem positive_side {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    ∀ᵐ x ∂law h t,0<x := by
  unfold law
  rw [ae_withDensity_iff (UnivariateML.NIG2Mixture.measurable_ig h t).ennreal_ofReal]
  exact ae_of_all _ fun x hx ↦ by
    by_contra! hn
    apply hx
    simp [igDensity,not_lt.mpr hn]

theorem density_integrable {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    Integrable (igDensity h t) :=
  Asymptotics.NIGDistinctEscape.density_integrable_of_mass
    (Asymptotics.NIGDistinctEscape.igDensity_continuous hh ht.le)
    (density_nonneg h t) (density_mass hh ht).le

/-- The positive-side IG density is bounded. Near zero use its established
continuity; on the tail the exponential and denominator both decrease. -/
theorem density_bounded {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    ∃ K : ℝ, ∀ x, igDensity h t x≤K := by
  have hc := Asymptotics.NIGDistinctEscape.igDensity_continuous hh ht.le
  obtain ⟨K,hK⟩ := (isCompact_Icc (a:=(0:ℝ)) (b:=1)).bddAbove_image hc.continuousOn
  let C := sqrt (h/(2*π))*exp (sqrt (2*h*t))
  refine ⟨max (max K 0) C,fun x ↦ ?_⟩
  rcases le_or_gt x 0 with hx|hx
  · simp [igDensity,not_lt.mpr hx]
  rcases le_or_gt x 1 with hx1|hx1
  · exact (hK ⟨x,⟨hx.le,hx1⟩,rfl⟩).trans ((le_max_left _ _).trans (le_max_left _ _))
  · apply le_trans _ (le_max_right _ _)
    unfold igDensity C
    rw [ite_eq_left hx]
    apply mul_le_mul
    · apply sqrt_le_sqrt
      apply div_le_div_of_nonneg_left hh.le (by positivity)
      have hpow : 1≤x^3 := one_le_pow₀ hx1.le
      nlinarith [mul_nonneg pi_pos.le (sub_nonneg.mpr hpow)]
    · apply exp_le_exp.mpr
      have h1 : 0≤h/(2*x) := by positivity
      have h2 : 0≤t*x := by positivity
      linarith
    · positivity
    · positivity

/-- Polynomial growth can be absorbed by an arbitrarily small positive
exponential tilt. Used for both tails of the IG law. -/
theorem power_exp_bound {c x : ℝ} (hc : 0<c) (hx : 0≤x) (k : ℕ) :
    x^k≤((k.factorial:ℝ)/c^k)*exp (c*x) := by
  have H := pow_div_factorial_le_exp (c*x) (mul_nonneg hc.le hx) k
  rw [mul_pow] at H
  have hF : 0<(k.factorial:ℝ) := by exact_mod_cast Nat.factorial_pos k
  have he := (div_le_iff₀ hF).mp H
  rw [show (k.factorial:ℝ)/c^k*exp (c*x)=exp (c*x)*(k.factorial:ℝ)/c^k by ring]
  apply (le_div_iff₀ (pow_pos hc k)).2
  linarith [mul_comm (c^k) (x^k)]

theorem power_integrable {h t : ℝ} (hh : 0<h) (ht : 0<t) (k : ℕ) :
    Integrable (fun x : ℝ ↦ x^k) (law h t) := by
  let C := (k.factorial:ℝ)/(t/2)^k*exp (sqrt (2*h*t)-sqrt (2*h*(t/2)))
  have hC : 0≤C := by unfold C; positivity
  rw [law,integrable_withDensity_iff_integrable_smul'
    ((Asymptotics.NIGDistinctEscape.igDensity_continuous hh ht.le).measurable.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg h t _),smul_eq_mul]
  apply ((density_integrable hh (half_pos ht)).const_mul C).mono'
  · exact ((UnivariateML.NIG2Mixture.measurable_ig h t).mul (by fun_prop)).aestronglyMeasurable
  · apply ae_of_all
    intro x
    by_cases hx : 0<x
    · rw [Real.norm_of_nonneg (by positivity [density_nonneg h t x])]
      have H := mul_le_mul_of_nonneg_left (power_exp_bound (half_pos ht) hx.le k) (density_nonneg h t x)
      apply H.trans_eq
      unfold C igDensity
      rw [ite_eq_left hx,ite_eq_left hx]
      have he : exp (sqrt (2*h*t)-h/(2*x)-t*x)*exp (t/2*x) =
          exp (sqrt (2*h*t)-sqrt (2*h*(t/2)))*
          exp (sqrt (2*h*(t/2))-h/(2*x)-t/2*x) := by
        rw [←exp_add,←exp_add]
        congr 1
        ring
      linear_combination (sqrt (h/(2*π*x^3))*(k.factorial:ℝ)/(t/2)^k)*he
    · simp [igDensity, hx]

theorem inverse_power_integrable {h t : ℝ} (hh : 0<h) (ht : 0<t) (k : ℕ) :
    Integrable (fun x : ℝ ↦ (x⁻¹)^k) (law h t) := by
  let C := (k.factorial:ℝ)/(h/4)^k*sqrt 2*exp (sqrt (2*h*t)-sqrt (2*(h/2)*t))
  have hC : 0≤C := by unfold C; positivity
  rw [law,integrable_withDensity_iff_integrable_smul'
    ((Asymptotics.NIGDistinctEscape.igDensity_continuous hh ht.le).measurable.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg h t _),smul_eq_mul]
  apply ((density_integrable (half_pos hh) ht).const_mul C).mono'
  · exact ((UnivariateML.NIG2Mixture.measurable_ig h t).mul (by fun_prop)).aestronglyMeasurable
  · apply ae_of_all
    intro x
    by_cases hx : 0<x
    · rw [Real.norm_of_nonneg (by positivity [density_nonneg h t x])]
      have H := mul_le_mul_of_nonneg_left
        (power_exp_bound (show 0<h/4 by positivity) (inv_nonneg.mpr hx.le) k) (density_nonneg h t x)
      apply H.trans_eq
      unfold C igDensity
      rw [ite_eq_left hx,ite_eq_left hx]
      have hs : sqrt (h/(2*π*x^3))=sqrt 2*sqrt ((h/2)/(2*π*x^3)) := by
        rw [←sqrt_mul (by norm_num : (0:ℝ)≤2)]
        congr 1
        ring
      rw [hs]
      have he : exp (sqrt (2*h*t)-h/(2*x)-t*x)*exp (h/4*x⁻¹) =
          exp (sqrt (2*h*t)-sqrt (2*(h/2)*t))*
          exp (sqrt (2*(h/2)*t)-(h/2)/(2*x)-t*x) := by
        rw [←exp_add,←exp_add]
        congr 1
        ring
      linear_combination (sqrt 2*sqrt ((h/2)/(2*π*x^3))*(k.factorial:ℝ)/(h/4)^k)*he
    · simp [igDensity,hx]

theorem log_integrable {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    Integrable (fun x ↦ log (igDensity h t x)) (law h t) := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  have hlog : Integrable log (law h t) := by
    have hi := (power_integrable hh ht 1).add (inverse_power_integrable hh ht 1)
    simp only [pow_one] at hi
    apply hi.mono' measurable_log.aestronglyMeasurable
    filter_upwards [positive_side hh ht] with x hx
    have h1 := log_le_sub_one_of_pos hx
    have h2 := log_le_sub_one_of_pos (inv_pos.mpr hx)
    rw [log_inv] at h2
    change ‖log x‖≤x+x⁻¹
    rw [Real.norm_eq_abs,abs_le]
    constructor <;> linarith [inv_nonneg.mpr hx.le]
  have hi := ((((integrable_const (log (h/(2*π))/2)).sub ((hlog.const_mul 3).div_const 2)).add
    (integrable_const (sqrt (2*h*t)))).sub ((inverse_power_integrable hh ht 1).const_mul (h/2))).sub
      ((power_integrable hh ht 1).const_mul t)
  apply hi.congr
  filter_upwards [positive_side hh ht] with x hx
  unfold igDensity
  rw [ite_eq_left hx,log_mul (by positivity) (exp_pos _).ne',log_exp,log_sqrt (by positivity),
    log_div hh.ne' (show 2*π*x^3≠0 by positivity),log_mul (by positivity : 2*π≠0) (pow_ne_zero _ hx.ne'),log_pow]
  simp only [Pi.sub_apply,Pi.add_apply,pow_one]
  rw [log_div hh.ne' (by positivity)]
  ring

#print axioms log_integrable
#print axioms inverse_power_integrable
#print axioms power_exp_bound
#print axioms power_integrable
#print axioms density_mass
#print axioms positive_side
#print axioms density_bounded
end Asymptotics.NIGContinuationIGLaw
end
