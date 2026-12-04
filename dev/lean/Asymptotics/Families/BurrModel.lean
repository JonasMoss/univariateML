module

public import Asymptotics.Families.Lomax
public import Asymptotics.Families.BurrCommon
public import Asymptotics.Confine.Basic
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.NormNum

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.Burr

/-- Shape, power and log-scale coordinates for log observations. -/
abbrev Chart := ℝ × ℝ × ℝ
@[expose] def domain : Set Chart := Ioi 0 ×ˢ (Ioi 0 ×ˢ univ)
@[expose] noncomputable def z (y : ℝ) (p : Chart) := p.2.1*(y-p.2.2)
@[expose] noncomputable def logDensity (y : ℝ) (p : Chart) :=
  log p.1+log p.2.1+z y p-(p.1+1)*UnivariateML.BurrHeld.softplus (z y p)
@[expose] noncomputable def law (p : Chart) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (exp (logDensity y p)))

theorem measurable_logDensity (p : Chart) : Measurable (fun y ↦ logDensity y p) := by
  unfold logDensity z UnivariateML.BurrHeld.softplus
  fun_prop

theorem continuous_logDensity (p : Chart) : Continuous (fun y ↦ logDensity y p) := by
  unfold logDensity z UnivariateML.BurrHeld.softplus
  have h : Continuous (fun y : ℝ ↦ p.2.1*(y-p.2.2)) := by fun_prop
  exact ((continuous_const.add h).sub (continuous_const.mul ((continuous_const.add (continuous_exp.comp h)).log (fun y ↦ (add_pos zero_lt_one (exp_pos (p.2.1*(y-p.2.2)))).ne'))))

theorem continuousOn_logDensity (y : ℝ) : ContinuousOn (logDensity y) domain := by
  intro p hp
  have hk : 0 < p.1 := hp.1
  have hc : 0 < p.2.1 := hp.2.1
  apply ContinuousAt.continuousWithinAt
  unfold logDensity z UnivariateML.BurrHeld.softplus
  fun_prop (disch := positivity)

/-- The existing physical likelihood differs from the log-data criterion
only by the Jacobian. -/
theorem physical_logDensity_eq {p : Chart} (_hp : p ∈ domain) (y : ℝ) :
    UnivariateML.BurrHeld.logDensity p.1 p.2.1 (exp p.2.2) (exp y) =
      logDensity y p-y := by
  unfold UnivariateML.BurrHeld.logDensity logDensity z
  rw [log_div (exp_ne_zero _) (exp_ne_zero _),log_exp,log_exp]
  ring

theorem softplus_shift (t : ℝ) :
    UnivariateML.BurrHeld.softplus (-t) = UnivariateML.BurrHeld.softplus t-t := by
  unfold UnivariateML.BurrHeld.softplus
  rw [show 1+exp (-t) = (1+exp t)/exp t by rw [exp_neg]; field_simp; ring,
    log_div (by positivity) (exp_ne_zero _),log_exp]

theorem logDensity_penalty (y : ℝ) {p : Chart} (hp : p ∈ domain) :
    logDensity y p ≤ log (p.1*p.2.1) -
      min p.2.1 (p.1*p.2.1)*|y-p.2.2| := by
  have hk : 0 < p.1 := hp.1
  have hc : 0 < p.2.1 := hp.2.1
  have hh := BurrCommon.softplus_penalty (z := z y p) hk
  rw [softplus_shift] at hh
  unfold logDensity
  rw [log_mul hk.ne' hc.ne']
  have he : min 1 p.1 * |z y p| =
      min p.2.1 (p.1*p.2.1)*|y-p.2.2| := by
    unfold z
    rw [abs_mul,abs_of_pos hc,← mul_assoc]
    rcases le_total 1 p.1 with h|h
    · rw [min_eq_left h,min_eq_left (by nlinarith)]; ring
    · rw [min_eq_right h,min_eq_right (by nlinarith)]
  linarith

theorem logDensity_upper (y : ℝ) {p : Chart} (hp : p ∈ domain) :
    logDensity y p ≤ log p.2.1-1 := by
  have h := BurrCommon.logKernel_le hp.1 (exp_pos (z y p))
  rw [log_exp] at h
  unfold logDensity UnivariateML.BurrHeld.softplus
  linarith

theorem shifted_upper (y : ℝ) {p : Chart} (hp : p ∈ domain) (hk : 2 ≤ p.1) :
    logDensity y p ≤ log p.2.1+2*log 2-|z y p+log p.1| := by
  have h := BurrCommon.shifted_logKernel_le (w := z y p+log p.1) hk
  have hk' : 0 < p.1 := hp.1
  rw [exp_add,exp_log hk',mul_div_cancel_right₀ _ hk'.ne'] at h
  unfold logDensity UnivariateML.BurrHeld.softplus
  linarith

/-- The power observation chart maps log-Burr to Lomax with unit rate. -/
@[expose] noncomputable def powerChart (p : Chart) (y : ℝ) := exp (z y p)

theorem measurable_powerChart (p : Chart) : Measurable (powerChart p) := by
  unfold powerChart z
  fun_prop

theorem powerChart_injective {p : Chart} (hp : p ∈ domain) : Function.Injective (powerChart p) := by
  intro a b h
  have hc : 0 < p.2.1 := hp.2.1
  exact sub_left_inj.mp (mul_left_cancel₀ hc.ne' (exp_injective h))

theorem powerChart_range {p : Chart} (hp : p ∈ domain) : range (powerChart p) = Ioi 0 := by
  have hc : 0 < p.2.1 := hp.2.1
  ext u
  constructor
  · rintro ⟨y,rfl⟩
    exact exp_pos _
  · intro hu
    have hu' : 0 < u := hu
    refine ⟨p.2.2+log u/p.2.1,?_⟩
    unfold powerChart z
    rw [show p.2.1*(p.2.2+log u/p.2.1-p.2.2) = log u by field_simp;ring,exp_log hu']

theorem powerChart_deriv (p : Chart) (y : ℝ) :
    HasDerivAt (powerChart p) (p.2.1*powerChart p y) y := by
  unfold powerChart z
  simpa [mul_comm] using (((hasDerivAt_id y).sub_const p.2.2).const_mul p.2.1).exp

theorem density_eq_lomax {p : Chart} (hp : p ∈ domain) (y : ℝ) :
    ENNReal.ofReal (exp (logDensity y p)) =
      ENNReal.ofReal |p.2.1*powerChart p y| *
        ENNReal.ofReal (exp (Lomax.logDensity (powerChart p y) (p.1,1))) := by
  have hc : 0 < p.2.1 := hp.2.1
  have hpos : 0 < p.2.1*powerChart p y := mul_pos hc (exp_pos _)
  rw [abs_of_pos hpos,← ENNReal.ofReal_mul hpos.le]
  congr 1
  unfold logDensity powerChart Lomax.logDensity UnivariateML.Lomax.logDensity
    UnivariateML.BurrHeld.softplus
  simp only [log_one,add_zero,one_mul]
  rw [show log p.1+log p.2.1+z y p-(p.1+1)*log (1+exp (z y p)) =
    log p.2.1+z y p+(log p.1-(p.1+1)*log (1+exp (z y p))) by ring,
    exp_add,exp_add,exp_log hc]

theorem map_powerChart_law {p : Chart} (hp : p ∈ domain) :
    (law p).map (powerChart p) = Lomax.law (p.1,1) := by
  apply Measure.ext
  intro A hA
  rw [Measure.map_apply (measurable_powerChart p) hA,law,
    withDensity_apply _ ((measurable_powerChart p) hA),Lomax.law,withDensity_apply _ hA]
  have hj := lintegral_image_eq_lintegral_abs_deriv_mul ((measurable_powerChart p) hA)
    (fun y _ ↦ (powerChart_deriv p y).hasDerivWithinAt)
    (powerChart_injective hp).injOn
    (fun u ↦ ENNReal.ofReal (exp (Lomax.logDensity u (p.1,1))))
  have he : powerChart p '' (powerChart p ⁻¹' A) = Ioi 0 ∩ A := by
    rw [image_preimage_eq_inter_range,powerChart_range hp,inter_comm]
  rw [he] at hj
  calc
    _ = _ := setLIntegral_congr_fun ((measurable_powerChart p) hA) (fun y _ ↦ density_eq_lomax hp y)
    _ = _ := hj.symm
    _ = _ := by
      rw [← lintegral_indicator (measurableSet_Ioi.inter hA),← lintegral_indicator hA]
      apply lintegral_congr
      intro u
      by_cases hu : 0 < u <;> by_cases ha : u ∈ A <;> simp [hu,ha]

theorem law_probability {p : Chart} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  let := Lomax.law_isProbabilityMeasure (p := (p.1,1)) ⟨hp.1,zero_lt_one⟩
  constructor
  have h := congrArg (fun m : Measure ℝ ↦ m univ) (map_powerChart_law hp)
  rw [Measure.map_apply (measurable_powerChart p) MeasurableSet.univ,preimage_univ] at h
  rw [measure_univ (μ := Lomax.law (p.1,1))] at h
  exact h

theorem integrable_observation {p : Chart} (hp : p ∈ domain) :
    Integrable (fun y : ℝ ↦ y) (law p) := by
  let := law_probability hp
  have hi := Lomax.integrable_log_observation (p := (p.1,1)) ⟨hp.1,zero_lt_one⟩
  rw [← map_powerChart_law hp] at hi
  have h := hi.comp_measurable (measurable_powerChart p)
  have he : log ∘ powerChart p = (fun y ↦ z y p) := by
    funext y
    simp [powerChart,z]
  rw [he] at h
  have hc : 0 < p.2.1 := hp.2.1
  have h' := (h.div_const p.2.1).add (integrable_const p.2.2)
  convert h' using 1
  funext y
  simp only [Pi.add_apply,z]
  field_simp
  ring

theorem softplus_bound (t : ℝ) :
    0 ≤ UnivariateML.BurrHeld.softplus t ∧
    UnivariateML.BurrHeld.softplus t ≤ log 2+|t| := by
  have h (u : ℝ) (hu : u ≤ 0) : UnivariateML.BurrHeld.softplus u ≤ log 2 := by
    unfold UnivariateML.BurrHeld.softplus
    exact log_le_log (by positivity) (by linarith [exp_le_one_iff.mpr hu])
  refine ⟨log_nonneg (by linarith [exp_pos t]),?_⟩
  by_cases ht : t ≤ 0
  · exact (h t ht).trans (le_add_of_nonneg_right (abs_nonneg _))
  · have hh := h (-t) (by linarith)
    rw [softplus_shift] at hh
    rw [abs_of_nonneg (le_of_not_ge ht)]
    linarith

theorem integrable_logDensity {p q : Chart} (hp : p ∈ domain) (_hq : q ∈ domain) :
    Integrable (fun y ↦ logDensity y q) (law p) := by
  let := law_probability hp
  have hz : Integrable (fun y ↦ z y q) (law p) :=
    ((integrable_observation hp).sub (integrable_const _)).const_mul _
  have hi : Integrable (fun y ↦ UnivariateML.BurrHeld.softplus (z y q)) (law p) := by
    refine ((integrable_const (log 2)).add hz.norm).mono'
      (by apply Measurable.aestronglyMeasurable; unfold UnivariateML.BurrHeld.softplus z; fun_prop) ?_
    filter_upwards with y
    have h := softplus_bound (z y q)
    change ‖UnivariateML.BurrHeld.softplus (z y q)‖ ≤ log 2+‖z y q‖
    simpa [Real.norm_eq_abs,abs_of_nonneg h.1] using h.2
  exact ((integrable_const _).add hz).sub (hi.const_mul _)

theorem law_interval_pos (p : Chart) {a b : ℝ} (hab : a < b) :
    0 < law p (Ioo a b) := by
  refine bot_lt_iff_ne_bot.mpr ?_
  intro hz
  have hm := (measurable_logDensity p).exp.ennreal_ofReal
  have h := (withDensity_apply_eq_zero hm).mp hz
  have he : {x | ENNReal.ofReal (exp (logDensity x p)) ≠ 0} ∩ Ioo a b = Ioo a b := by
    ext x
    simp [exp_pos]
  rw [he] at h
  exact (isOpen_Ioo.measure_pos (μ := (volume : Measure ℝ)) (nonempty_Ioo.mpr hab)).ne' h

end Asymptotics.Burr

end
