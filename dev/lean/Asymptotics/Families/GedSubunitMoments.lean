module

public import Asymptotics.Families.Ged
public import Asymptotics.NonSmooth.Laplace
import all Asymptotics.NonSmooth.Laplace
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GedSubunit

abbrev Parameter := Ged.Parameter
def domain : Set Parameter := {p | 0<p.2.1 ∧ 0<p.2.2}
noncomputable abbrev logDensity := Ged.logDensity
noncomputable abbrev density := Ged.density
noncomputable abbrev law := Ged.law
open Ged (integral_kernel_moment)

theorem integral_standardized_kernel_moment {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    (∫ x : ℝ, (|x-p.1|/p.2.1)^q * exp (- (|x-p.1|/p.2.1)^p.2.2)) =
      p.2.1 * (2 * ((1/p.2.2) * Gamma ((q+1)/p.2.2))) := by
  have hs := hp.1
  let f (z : ℝ) := |z|^q * exp (-|z|^p.2.2)
  let g (z : ℝ) := f (p.2.1⁻¹*z)
  have ht := (measurePreserving_add_right (volume : Measure ℝ) (-p.1)).integral_comp
    (Homeomorph.addRight (-p.1)).measurableEmbedding g
  have h : (∫ x : ℝ, (|x-p.1|/p.2.1)^q * exp (- (|x-p.1|/p.2.1)^p.2.2)) =
      ∫ x, g (x+ -p.1) := by
    apply integral_congr_ae
    filter_upwards [] with x
    simp [g,f,abs_mul,abs_of_pos (inv_pos.mpr hs),div_eq_mul_inv,sub_eq_add_neg,mul_comm]
  rw [h,ht]
  change (∫ x, f (p.2.1⁻¹*x)) = _
  rw [Measure.integral_comp_inv_mul_left,abs_of_pos hs,smul_eq_mul]
  rw [integral_kernel_moment (hp.2) hq]


theorem density_eq {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    density p x = (2*p.2.1*Gamma (1+1/p.2.2))⁻¹ *
      exp (-(|x-p.1|/p.2.1)^p.2.2) := by
  have hν : 0 < p.2.2 := hp.2
  have hs := hp.1
  have hG := Gamma_pos_of_pos (show 0 < 1+1/p.2.2 by positivity)
  unfold density Ged.density Ged.logDensity
  rw [show -log (2*p.2.1*Gamma (1+1/p.2.2)) - (|x-p.1|/p.2.1)^p.2.2 = -log (2*p.2.1*Gamma (1+1/p.2.2)) + - (|x-p.1|/p.2.1)^p.2.2 by ring, exp_add,exp_neg,exp_log (by positivity : 0 < 2*p.2.1*Gamma (1+1/p.2.2))]

theorem integral_density {p : Parameter} (hp : p ∈ domain) :
    (∫ x, density p x) = 1 := by
  have hv : 0 < p.2.2 := hp.2
  have hs := hp.1
  simp_rw [density_eq hp]
  rw [integral_const_mul]
  have hh := integral_standardized_kernel_moment hp (q := 0) (by norm_num)
  simp only [rpow_zero,one_mul,zero_add] at hh
  rw [hh,add_comm 1 _,Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [(Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  constructor
  unfold law Ged.law
  rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal
      (Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero))
      (ae_of_all _ fun x ↦ (exp_pos _).le),integral_density hp,ENNReal.ofReal_one]

theorem measurable_logDensity (p : Parameter) : Measurable (fun x ↦ logDensity x p) := by
  exact Ged.measurable_logDensity p

theorem measurable_density (p : Parameter) : Measurable (density p) :=
  continuous_exp.measurable.comp (measurable_logDensity p)

theorem integral_abs_standardized_rpow {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    (∫ x, (|x-p.1|/p.2.1)^q ∂law p) =
      Gamma ((q+1)/p.2.2) / Gamma (1/p.2.2) := by
  have hs := hp.1
  have hv := hp.2
  have hG := Gamma_pos_of_pos (one_div_pos.mpr hv)
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul
    (measurable_density p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul]
  simp_rw [density_eq hp, mul_assoc, mul_comm (exp _) (_ ^ q)]
  rw [integral_const_mul, integral_standardized_kernel_moment hp hq,
    add_comm 1 _, Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [hG.ne']

theorem integrable_abs_standardized_rpow {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    Integrable (fun x ↦ (|x-p.1|/p.2.1)^q) (law p) := by
  apply Integrable.of_integral_ne_zero
  rw [integral_abs_standardized_rpow hp hq]
  exact (div_pos (Gamma_pos_of_pos (div_pos (by linarith) (hp.2)))
    (Gamma_pos_of_pos (one_div_pos.mpr (hp.2)))).ne'


/-- The location score in kernel width coordinates, defined also at the
null event of an observation exactly at the true join. -/
noncomputable def locationScore (p : Parameter) (x : ℝ) :=
  p.2.2/p.2.1 * NonSmooth.absSlope (x-p.1) * (|x-p.1|/p.2.1)^(p.2.2-1)

theorem location_score_measurable (p : Parameter) : Measurable (locationScore p) := by
  have hS : Measurable NonSmooth.absSlope := by
    unfold NonSmooth.absSlope
    exact Measurable.ite measurableSet_Ioi measurable_const
      (Measurable.ite measurableSet_Iio measurable_const measurable_const)
  unfold locationScore
  exact (measurable_const.mul (hS.comp (by fun_prop))).mul (by fun_prop)

theorem law_no_atom (p : Parameter) : ∀ᵐ x ∂law p, x≠p.1 := by
  let : NullSingletonClass (law p) := by unfold law Ged.law; infer_instance
  exact (law p).ae_ne p.1

theorem location_score_sq (p : Parameter) (hp : p∈domain) {x : ℝ} (hx : x≠p.1) :
    locationScore p x ^ 2 = (p.2.2/p.2.1)^2*(|x-p.1|/p.2.1)^(2*p.2.2-2) := by
  have hS : NonSmooth.absSlope (x-p.1)^2=1 := by
    rcases lt_or_gt_of_ne hx with h | h
    · simp [NonSmooth.absSlope,sub_neg.mpr h,not_lt_of_ge (sub_neg.mpr h).le]
    · simp [NonSmooth.absSlope,sub_pos.mpr h]
  unfold locationScore
  rw [mul_pow,mul_pow,hS,mul_one]
  have he : ((|x-p.1|/p.2.1)^(p.2.2-1))^2 = (|x-p.1|/p.2.1)^(2*p.2.2-2) := by
    rw [← rpow_natCast ((|x-p.1|/p.2.1)^(p.2.2-1)) 2,← rpow_mul (div_nonneg (abs_nonneg _) hp.1.le)]
    congr 1
    push_cast
    ring
  rw [he]

/-- Exact finite information for the location coordinate, on the entire
square-integrable cusp stratum. -/
theorem location_information {p : Parameter} (hp : p∈domain) (hv : 1/2 < p.2.2) :
    (∫ x, locationScore p x ^ 2 ∂law p) =
      (p.2.2/p.2.1)^2*Gamma ((2*p.2.2-1)/p.2.2)/Gamma (1/p.2.2) := by
  rw [show (∫ x, locationScore p x ^ 2 ∂law p) =
      ∫ x, (p.2.2/p.2.1)^2*(|x-p.1|/p.2.1)^(2*p.2.2-2) ∂law p from
      integral_congr_ae ((law_no_atom p).mono fun x hx ↦ location_score_sq p hp hx),
    integral_const_mul,integral_abs_standardized_rpow hp (by linarith : -1 < 2*p.2.2-2)]
  have he : 2*p.2.2-2+1=2*p.2.2-1 := by ring
  rw [he]
  ring

theorem location_score_memLp {p : Parameter} (hp : p∈domain) (hv : 1/2 < p.2.2) :
    MemLp (locationScore p) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq (location_score_measurable p).aestronglyMeasurable).mpr
  apply Integrable.of_integral_ne_zero
  rw [location_information hp hv]
  have hv' := hp.2
  have hw := hp.1
  exact (div_pos (mul_pos (sq_pos_of_pos (div_pos hv' hw))
    (Gamma_pos_of_pos (div_pos (by linarith) hv')))
    (Gamma_pos_of_pos (one_div_pos.mpr hv'))).ne'


theorem location_score_centered {p : Parameter} (_hp : p∈domain) :
    (∫ x, locationScore p x ∂law p)=0 := by
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul
    (measurable_density p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = Ged.density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul]
  let f (z : ℝ) := Ged.density (0,p.2.1,p.2.2) z *
    locationScore (0,p.2.1,p.2.2) z
  have hshift : (∫ x, Ged.density p x*locationScore p x) = ∫ x, f (x + -p.1) := by
    apply integral_congr_ae
    filter_upwards [] with x
    simp [f,Ged.density,Ged.logDensity,locationScore,sub_eq_add_neg]
  rw [hshift,(measurePreserving_add_right (volume : Measure ℝ) (-p.1)).integral_comp
    (Homeomorph.addRight (-p.1)).measurableEmbedding f]
  apply NonSmooth.Laplace.integral_odd_zero
  intro z
  simp [f,Ged.density,Ged.logDensity,locationScore,NonSmooth.Laplace.absSlope_odd]

theorem location_score_variance {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) :
    Var[locationScore p;law p] =
      (p.2.2/p.2.1)^2*Gamma ((2*p.2.2-1)/p.2.2)/Gamma (1/p.2.2) := by
  let := law_isProbabilityMeasure hp
  rw [variance_eq_sub (location_score_memLp hp hv),location_score_centered hp]
  simpa only [Pi.pow_apply,zero_pow (by decide : 2≠0),sub_zero] using location_information hp hv

/-- The score is the actual location derivative away from the join. -/
theorem location_score_derivative {p : Parameter} (hp : p∈domain) {x : ℝ} (hx : x≠p.1) :
    HasDerivAt (fun t ↦ logDensity x (t,p.2.1,p.2.2)) (locationScore p x) p.1 := by
  have hw := hp.1
  have hv := hp.2
  rcases lt_or_gt_of_ne hx with hx | hx
  · have h := ((hasDerivAt_id p.1).sub_const x).div_const p.2.1
    have hpos : 0<(p.1-x)/p.2.1 := div_pos (sub_pos.mpr hx) hw
    have hr := (h.rpow_const (p := p.2.2) (Or.inl hpos.ne')).const_sub (-log (2*p.2.1*Gamma (1+1/p.2.2)))
    have he : -(1/p.2.1*p.2.2*((id p.1-x)/p.2.1)^(p.2.2-1)) = locationScore p x := by
      simp only [locationScore,NonSmooth.absSlope,sub_neg.mpr hx,not_lt_of_ge (sub_neg.mpr hx).le,
        abs_of_neg (sub_neg.mpr hx),neg_sub,id_eq,one_div,ite_false,ite_true]
      ring
    rw [he] at hr
    apply hr.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hx] with t ht
    change Ged.logDensity x (t,p.2.1,p.2.2) =
      -log (2*p.2.1*Gamma (1+1/p.2.2))-((t-x)/p.2.1)^p.2.2
    rw [Ged.logDensity,abs_of_neg (sub_neg.mpr ht),neg_sub]
  · have h := ((hasDerivAt_id p.1).const_sub x).div_const p.2.1
    have hpos : 0<(x-p.1)/p.2.1 := div_pos (sub_pos.mpr hx) hw
    have hr := (h.rpow_const (p := p.2.2) (Or.inl hpos.ne')).const_sub (-log (2*p.2.1*Gamma (1+1/p.2.2)))
    have he : -(-1/p.2.1*p.2.2*((x-id p.1)/p.2.1)^(p.2.2-1)) = locationScore p x := by
      simp only [locationScore,NonSmooth.absSlope,sub_pos.mpr hx,abs_of_pos (sub_pos.mpr hx),
        ite_true,id_eq]
      ring
    rw [he] at hr
    apply hr.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hx] with t ht
    change Ged.logDensity x (t,p.2.1,p.2.2) =
      -log (2*p.2.1*Gamma (1+1/p.2.2))-((x-t)/p.2.1)^p.2.2
    rw [Ged.logDensity,abs_of_pos (sub_pos.mpr ht)]

/-- A subunit power cannot have a finite local Lipschitz constant at
its join, even though its score has a finite second moment. -/
theorem no_cusp_lipschitz {v : ℝ} (_hv : 0<v) (hv1 : v<1)
    (r : ℝ) (hr : 0<r) (C : ℝ) :
    ∃ t : ℝ, 0<t ∧ t<r ∧ t^v > C*t := by
  have h := tendsto_rpow_neg_nhdsGT_zero (show v-1<0 by linarith)
  have hsmall : ∀ᶠ t : ℝ in 𝓝[>] 0, t<r :=
    nhdsWithin_le_nhds (Iio_mem_nhds hr)
  have hpos : ∀ᶠ t : ℝ in 𝓝[>] 0, 0<t := self_mem_nhdsWithin
  obtain ⟨t,ht,ht',hlarge⟩ := (hpos.and
    (hsmall.and (h.eventually_gt_atTop C))).exists
  refine ⟨t,ht,ht',?_⟩
  have ht0 : 0<t := ht
  rw [rpow_sub_one ht0.ne'] at hlarge
  exact (lt_div_iff₀ ht0).mp hlarge

theorem integrable_logDensity_truth {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  let := law_isProbabilityMeasure hp
  exact (integrable_const _).sub (integrable_abs_standardized_rpow hp (by linarith [hp.2]))

theorem logDensity_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x, logDensity x p = logDensity x w) : p = w := by
  have hvp : 0 < p.2.2 := hp.2
  have hvw : 0 < w.2.2 := hw.2
  have h_peak (a : Parameter) (ha : a ∈ domain) (x : ℝ) (hx : x ≠ a.1) :
      logDensity x a < logDensity a.1 a := by
    have hv := ha.2
    have hr := rpow_pos_of_pos (div_pos (abs_pos.mpr (sub_ne_zero.mpr hx)) ha.1) a.2.2
    simp only [logDensity,Ged.logDensity,sub_self,abs_zero,zero_div,zero_rpow hv.ne',sub_zero]
    linarith
  have hμ : p.1 = w.1 := by
    by_contra hn
    have h₁ := h_peak p hp w.1 (Ne.symm hn)
    have h₂ := h_peak w hw p.1 hn
    rw [h w.1,h p.1] at h₁
    linarith
  have hconst := h p.1
  simp only [logDensity,Ged.logDensity,sub_self,abs_zero,zero_div,zero_rpow hvp.ne',sub_zero,
    ← hμ,zero_rpow hvw.ne'] at hconst
  have hpow (x : ℝ) : (|x-p.1|/p.2.1)^p.2.2 = (|x-p.1|/w.2.1)^w.2.2 := by
    have hx := h x
    unfold logDensity Ged.logDensity at hx
    rw [← hμ] at hx
    linarith
  have hs : p.2.1 = w.2.1 := by
    have hh := hpow (p.1+p.2.1)
    rw [add_sub_cancel_left,abs_of_pos hp.1,div_self hp.1.ne',one_rpow] at hh
    have he := (rpow_left_inj (div_nonneg hp.1.le hw.1.le) zero_le_one hvw.ne').mp
      (hh.symm.trans (one_rpow w.2.2).symm)
    exact (div_eq_one_iff_eq hw.1.ne').mp he
  have hv : p.2.2 = w.2.2 := by
    have hh := hpow (p.1+2*p.2.1)
    rw [add_sub_cancel_left,abs_of_pos (mul_pos (by norm_num) hp.1),
      ← hs, mul_div_cancel_right₀ _ hp.1.ne'] at hh
    exact (rpow_right_inj (by norm_num : (0:ℝ) < 2) (by norm_num)).mp hh
  exact Prod.ext hμ (Prod.ext hs hv)

theorem continuous_logDensity_obs {p : Parameter} (hp : p ∈ domain) :
    Continuous (fun x ↦ logDensity x p) := by
  unfold logDensity Ged.logDensity
  exact continuous_const.sub ((Real.continuous_rpow_const (hp.2.le)).comp
    ((continuous_id.sub continuous_const).abs.div_const _))

theorem continuousOn_logDensity_param (x : ℝ) : ContinuousOn (logDensity x) domain := by
  intro p hp
  have hs := hp.1
  have hv := hp.2
  have h1 : ContinuousAt (fun p : Parameter ↦ p.2.1) p := by fun_prop
  have h2 : ContinuousAt (fun p : Parameter ↦ p.2.2) p := by fun_prop
  have h3 : ContinuousAt (fun p : Parameter ↦ 1+1/p.2.2) p :=
    (continuousAt_const (y := (1:ℝ))).add ((continuousAt_const (y := (1:ℝ))).div h2 hv.ne')
  have hG := Gamma_pos_of_pos (show 0 < 1+1/p.2.2 by positivity)
  have hGa : ContinuousAt Gamma (1+1/p.2.2) :=
    (hasDerivAt_Gamma_of_pos (show 0 < 1+1/p.2.2 by positivity)).continuousAt
  have h4 : ContinuousAt (fun p : Parameter ↦ Gamma (1+1/p.2.2)) p :=
    hGa.comp' (f := fun q : Parameter ↦ 1+1/q.2.2) h3
  have hN := (((continuousAt_const (y := (2:ℝ))).mul h1).mul h4).log
    (show 2*p.2.1*Gamma (1+1/p.2.2) ≠ 0 by positivity)
  have hA : ContinuousAt (fun p : Parameter ↦ |x-p.1|/p.2.1) p := by
    exact ((continuousAt_const.sub (continuous_fst.continuousAt)).abs.div h1 hs.ne')
  exact (hN.neg.sub (hA.rpow h2 (Or.inr hv))).continuousWithinAt

theorem integrable_logDensity {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  let := law_isProbabilityMeasure hp
  let v := w.2.2
  let A := p.2.1 + |p.1-w.1|
  have hA : 0 < A := by dsimp [A]; linarith [hp.1,abs_nonneg (p.1-w.1)]
  let r (x : ℝ) := |x-p.1|/p.2.1
  have hr (x : ℝ) : 0 ≤ r x := div_nonneg (abs_nonneg _) hp.1.le
  have hv : 0 < v := hw.2
  let K := (2*A/w.2.1)^v
  have hK : 0 ≤ K := rpow_nonneg (div_nonneg (by positivity) hw.1.le) _
  have hi : Integrable (fun x ↦ K*(1+(r x)^v)) (law p) :=
    ((integrable_const _).add (integrable_abs_standardized_rpow hp (by linarith))).const_mul _
  apply (integrable_const (-log (2*w.2.1*Gamma (1+1/v)))).sub
  apply hi.mono' (by
    apply Measurable.aestronglyMeasurable
    fun_prop)
  filter_upwards [] with x
  have ht := abs_sub_le x p.1 w.1
  have he : |x-p.1| = p.2.1*r x := by dsimp [r]; field_simp [hp.1.ne']
  have hL : |x-w.1| ≤ 2*A*max 1 (r x) := by
    rw [he] at ht
    have h₁ := mul_le_mul_of_nonneg_left (le_max_right 1 (r x)) hp.1.le
    have h₂ := mul_le_mul_of_nonneg_left (le_max_left 1 (r x)) (abs_nonneg (p.1-w.1))
    have h₃ : 0 ≤ A*max 1 (r x) := mul_nonneg hA.le (zero_le_one.trans (le_max_left _ _))
    dsimp [A] at *
    nlinarith
  have hR := rpow_le_rpow (div_nonneg (abs_nonneg _) hw.1.le)
    (div_le_div_of_nonneg_right hL hw.1.le) hv.le
  have he' : 2*A*max 1 (r x)/w.2.1 = max 1 (r x)*(2*A/w.2.1) := by ring
  rw [he',mul_rpow (zero_le_one.trans (le_max_left _ _))
    (div_nonneg (by positivity) hw.1.le)] at hR
  rw [Real.norm_of_nonneg (rpow_nonneg (div_nonneg (abs_nonneg _) hw.1.le) _)]
  change (|x-w.1|/w.2.1)^v ≤ _
  apply hR.trans
  by_cases hh : 1 ≤ r x
  · rw [max_eq_right hh]
    dsimp [K]
    nlinarith
  · rw [max_eq_left (le_of_not_ge hh),one_rpow,one_mul]
    dsimp [K]
    nlinarith [rpow_nonneg (hr x) v]

/-- Strict population separation by the log inequality and identifiability. -/
theorem integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain)
    (hw : w ∈ domain) (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  let f := density p
  let r := density w
  let F := fun x ↦ r x - f x - f x*(logDensity x w-logDensity x p)
  have hf (x : ℝ) : 0 < f x := exp_pos _
  have hr (x : ℝ) : 0 < r x := exp_pos _
  have hF : Continuous F :=
    ((continuous_exp.comp (continuous_logDensity_obs hw)).sub
      (continuous_exp.comp (continuous_logDensity_obs hp))).sub
      ((continuous_exp.comp (continuous_logDensity_obs hp)).mul
        ((continuous_logDensity_obs hw).sub (continuous_logDensity_obs hp)))
  have hweight : Integrable (fun x ↦ f x*(logDensity x w-logDensity x p)) := by
    have h := (integrable_logDensity hp hw).sub (integrable_logDensity_truth hp)
    unfold law Ged.law at h
    rw [integrable_withDensity_iff_integrable_smul' (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (hf x).le
    simpa only [he,smul_eq_mul,Pi.sub_apply,f] using h
  have hfi : Integrable f :=
    Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero)
  have hri : Integrable r :=
    Integrable.of_integral_ne_zero ((integral_density hw).trans_ne one_ne_zero)
  have he (x : ℝ) : F x = f x*(r x/f x-1-log (r x/f x)) := by
    unfold F
    rw [log_div (hr x).ne' (hf x).ne']
    change r x-f x-f x*(logDensity x w-logDensity x p) =
      f x*(r x/f x-1-(log (exp (logDensity x w))-log (exp (logDensity x p))))
    rw [log_exp,log_exp]
    field_simp [(hf x).ne']
  have hn (x : ℝ) : 0 ≤ F x := by
    rw [he]
    exact mul_nonneg (hf x).le (sub_nonneg.mpr (log_le_sub_one_of_pos (div_pos (hr x) (hf x))))
  obtain ⟨y,hy⟩ : ∃ y, f y ≠ r y := by
    by_contra! h
    apply hne
    symm
    apply logDensity_identifiable hp hw
    intro x
    exact exp_injective (h x)
  have hstrict : 0 < F y := by
    rw [he]
    have hd : r y/f y ≠ 1 := by
      intro h
      exact hy ((div_eq_one_iff_eq (hf y).ne').mp h).symm
    exact mul_pos (hf y) (sub_pos.mpr (log_lt_sub_one_of_pos (div_pos (hr y) (hf y)) hd))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF ((hri.sub hfi).sub hweight)
    hn (x := y) hstrict.ne'
  have hLaw : (∫ x, logDensity x w-logDensity x p ∂law p) =
      ∫ x, f x*(logDensity x w-logDensity x p) := by
    unfold law Ged.law
    rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he' (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (hf x).le
    simp only [he',smul_eq_mul]
    rfl
  rw [show (∫ x,F x) = (∫ x,r x-f x) - ∫ x,f x*(logDensity x w-logDensity x p) from
    integral_sub (hri.sub hfi) hweight,integral_sub hri hfi,
    show (∫ x,r x) = 1 from integral_density hw,
    show (∫ x,f x) = 1 from integral_density hp,← hLaw,
    integral_sub (integrable_logDensity hp hw) (integrable_logDensity_truth hp)] at hpos
  linarith

end Asymptotics.GedSubunit
end
