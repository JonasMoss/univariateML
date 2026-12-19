module

public import Asymptotics.Families.GedSubunitMoments
public import Asymptotics.Chaining.L2PathContinuity
import Mathlib.Analysis.MeanInequalitiesPow

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GedSubunit

noncomputable def locationInformation (p : Parameter) :=
  (p.2.2/p.2.1)^2*Gamma ((2*p.2.2-1)/p.2.2)/Gamma (1/p.2.2)

theorem locationInformation_pos {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) :
    0<locationInformation p := by
  unfold locationInformation
  exact div_pos (mul_pos (sq_pos_of_pos (div_pos hp.2 hp.1))
    (Gamma_pos_of_pos (div_pos (by linarith) hp.2))) (Gamma_pos_of_pos (one_div_pos.mpr hp.2))

/-- Subadditivity of the subunit power gives a uniform, vanishing bound on
the log likelihood ratio of two fixed-width, fixed-shape location laws. -/
theorem contrast_abs_bound {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1) (t x : ℝ) :
    |logDensity x (t,p.2.1,p.2.2)-logDensity x p|≤(|t-p.1|/p.2.1)^p.2.2 := by
  have hw := hp.1
  have hv0 := hp.2
  let a := |x-t|/p.2.1
  let b := |x-p.1|/p.2.1
  let d := |t-p.1|/p.2.1
  have ha : 0≤a := by dsimp [a]; positivity
  have hb : 0≤b := by dsimp [b]; positivity
  have hd : 0≤d := by dsimp [d]; positivity
  have h1 : a≤b+d := by
    dsimp [a,b,d]
    rw [← add_div,abs_sub_comm t p.1]
    exact div_le_div_of_nonneg_right (abs_sub_le x p.1 t) hw.le
  have h2 : b≤a+d := by
    dsimp [a,b,d]
    rw [← add_div]
    exact div_le_div_of_nonneg_right (abs_sub_le x t p.1) hw.le
  have h1' := (rpow_le_rpow ha h1 hv0.le).trans (rpow_add_le_add_rpow hb hd hv0.le hv)
  have h2' := (rpow_le_rpow hb h2 hv0.le).trans (rpow_add_le_add_rpow ha hd hv0.le hv)
  change |(-log (2*p.2.1*Gamma (1+1/p.2.2))-a^p.2.2)-
    (-log (2*p.2.1*Gamma (1+1/p.2.2))-b^p.2.2)|≤d^p.2.2
  apply abs_le.mpr
  constructor <;> linarith

theorem law_shift_le {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1) (t : ℝ) :
    law p ≤ ENNReal.ofReal (exp ((|t-p.1|/p.2.1)^p.2.2)) • law (t,p.2.1,p.2.2) := by
  unfold law Ged.law
  rw [← withDensity_smul _ (measurable_density (t,p.2.1,p.2.2)).ennreal_ofReal]
  apply withDensity_mono
  filter_upwards [] with x
  have h := (abs_le.mp (contrast_abs_bound hp hv t x)).1
  have he : logDensity x p ≤ ((|t-p.1|/p.2.1)^p.2.2)+logDensity x (t,p.2.1,p.2.2) := by linarith
  have hh := exp_le_exp.mpr he
  rw [exp_add] at hh
  change ENNReal.ofReal (exp (logDensity x p)) ≤ ENNReal.ofReal (exp ((|t-p.1|/p.2.1)^p.2.2))*
    ENNReal.ofReal (exp (logDensity x (t,p.2.1,p.2.2)))
  rw [← ENNReal.ofReal_mul (exp_pos _).le]
  exact ENNReal.ofReal_le_ofReal hh

theorem score_shift_bounds {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2)
    (hv1 : p.2.2≤1) (t : ℝ) :
    MemLp (locationScore (t,p.2.1,p.2.2)) 2 (law p) ∧
    locationInformation p / exp ((|t-p.1|/p.2.1)^p.2.2) ≤
      ∫ x, locationScore (t,p.2.1,p.2.2) x ^ 2 ∂law p ∧
    (∫ x, locationScore (t,p.2.1,p.2.2) x ^ 2 ∂law p) ≤
      exp ((|t-p.1|/p.2.1)^p.2.2)*locationInformation p := by
  let q : Parameter := (t,p.2.1,p.2.2)
  have hq : q∈domain := hp
  have hqv : 1/2<q.2.2 := hv
  let C := exp ((|t-p.1|/p.2.1)^p.2.2)
  have hC : 0<C := exp_pos _
  have h1 : law p ≤ ENNReal.ofReal C • law q := law_shift_le hp hv1 t
  have h2 : law q ≤ ENNReal.ofReal C • law p := by
    have h := law_shift_le hq hv1 p.1
    simpa [q,C,abs_sub_comm p.1 t] using h
  let F := locationScore q
  have hF := location_score_memLp hq hqv
  have hF2 : Integrable (fun x ↦ F x^2) (law q) := hF.integrable_sq
  have hF2' : Integrable (fun x ↦ F x^2) (ENNReal.ofReal C • law q) :=
    (integrable_smul_measure (by simp [hC]) ENNReal.ofReal_ne_top).mpr hF2
  have hFp : Integrable (fun x ↦ F x^2) (law p) := hF2'.mono_measure h1
  have hFp' : Integrable (fun x ↦ F x^2) (ENNReal.ofReal C • law p) :=
    (integrable_smul_measure (by simp [hC]) ENNReal.ofReal_ne_top).mpr hFp
  have hM : MemLp F 2 (law p) :=
    (memLp_two_iff_integrable_sq (location_score_measurable q).aestronglyMeasurable).mpr hFp
  have hI : (∫ x,F x^2 ∂law q)=locationInformation p := location_information hq hqv
  have hu := integral_mono_measure h1 (ae_of_all _ fun x ↦ sq_nonneg (F x)) hF2'
  have hl := integral_mono_measure h2 (ae_of_all _ fun x ↦ sq_nonneg (F x)) hFp'
  rw [integral_smul_measure,ENNReal.toReal_ofReal hC.le,smul_eq_mul,hI] at hu
  rw [integral_smul_measure,ENNReal.toReal_ofReal hC.le,smul_eq_mul,hI] at hl
  exact ⟨hM,(div_le_iff₀ hC).mpr (by simpa only [mul_comm] using hl),hu⟩

theorem shifted_score_continuousAt {p : Parameter} (hp : p∈domain) {x : ℝ} (hx : x≠p.1) :
    ContinuousAt (fun t ↦ locationScore (t,p.2.1,p.2.2) x) p.1 := by
  have hR : 0 < |x-p.1| / p.2.1 := div_pos (abs_pos.mpr (sub_ne_zero.mpr hx)) hp.1
  have hC : ContinuousAt (fun t ↦ (|x-t|/p.2.1)^(p.2.2-1)) p.1 :=
    ((continuous_const.sub continuous_id).abs.div_const p.2.1).continuousAt.rpow_const
      (Or.inl hR.ne')
  rcases lt_or_gt_of_ne hx with hl | hr
  · have hd : (fun t ↦ locationScore (t,p.2.1,p.2.2) x) =ᶠ[𝓝 p.1]
        fun t ↦ -(p.2.2/p.2.1)*((|x-t|/p.2.1)^(p.2.2-1)) := by
      filter_upwards [Ioi_mem_nhds hl] with t ht
      simp [locationScore,NonSmooth.absSlope,sub_neg.mpr ht,not_lt_of_ge (sub_neg.mpr ht).le]
    exact (hC.const_mul _).congr_of_eventuallyEq hd
  · have hd : (fun t ↦ locationScore (t,p.2.1,p.2.2) x) =ᶠ[𝓝 p.1]
        fun t ↦ (p.2.2/p.2.1)*((|x-t|/p.2.1)^(p.2.2-1)) := by
      filter_upwards [Iio_mem_nhds hr] with t ht
      simp [locationScore,NonSmooth.absSlope,sub_pos.mpr ht]
    exact (hC.const_mul _).congr_of_eventuallyEq hd

/-- L2 continuity of the moving location score on the full finite-information
subunit stratum, without a pointwise Lipschitz majorant. -/
theorem location_score_L2_continuous {p : Parameter} (hp : p∈domain)
    (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    Tendsto (fun t : ℝ ↦ ∫ x,(locationScore (t,p.2.1,p.2.2) x-locationScore p x)^2 ∂law p)
      (𝓝 p.1) (𝓝 0) := by
  let := law_isProbabilityMeasure hp
  have hF (t : ℝ) := score_shift_bounds hp hv hv1 t
  have hC : Tendsto (fun t : ℝ ↦ exp ((|t-p.1|/p.2.1)^p.2.2)) (𝓝 p.1) (𝓝 1) := by
    have h : ContinuousAt (fun t : ℝ ↦ |t-p.1|/p.2.1) p.1 := ((continuous_id.sub continuous_const).abs.div_const _).continuousAt
    have h' := (continuous_rpow_const hp.2.le).continuousAt.comp h
    simpa [Function.comp_def,zero_rpow hp.2.ne'] using continuous_exp.continuousAt.tendsto.comp h'.tendsto
  have hNorm : Tendsto (fun t : ℝ ↦ ∫ x,locationScore (t,p.2.1,p.2.2) x^2 ∂law p)
      (𝓝 p.1) (𝓝 (locationInformation p)) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
      (by simpa only [div_eq_mul_inv,inv_one,mul_one] using (hC.inv₀ one_ne_zero).const_mul (locationInformation p))
      (by simpa only [one_mul] using hC.mul_const (locationInformation p))
      (Eventually.of_forall fun t ↦ (hF t).2.1) (Eventually.of_forall fun t ↦ (hF t).2.2)
  apply Chaining.l2_continuity_of_square_integrals _ _ (location_score_memLp hp hv)
    (Eventually.of_forall fun t ↦ (hF t).1)
  · filter_upwards [law_no_atom p] with x hx
    simpa using (shifted_score_continuousAt hp hx).tendsto
  · rw [location_information hp hv]
    exact hNorm


theorem location_score_intervalIntegrable {p : Parameter} (hp : p∈domain) (x s t : ℝ) :
    IntervalIntegrable (fun u ↦ locationScore (u,p.2.1,p.2.2) x) volume s t := by
  have hν := hp.2
  have hw := hp.1
  let k := p.2.2-1
  have hk : -1<k := by dsimp [k]; linarith
  have hbase : IntervalIntegrable (fun y : ℝ ↦ |y|^k) volume (x-t) (x-s) := by
    apply intervalIntegrable_of_even (fun y ↦ by rw [abs_neg])
    intro y hy
    have h := intervalIntegral.intervalIntegrable_rpow' hk (a := 0) (b := y)
    apply h.congr_uIoo
    intro z hz
    rw [uIoo_of_le hy.le] at hz
    change z^k=|z|^k
    rw [abs_of_pos hz.1]
  have hbase' := hbase.comp_sub_left x
  have he1 : x-(x-t)=t := by ring
  have he2 : x-(x-s)=s := by ring
  rw [he1,he2] at hbase'
  have hb := hbase'.symm
  have hbound (u : ℝ) : ‖locationScore (u,p.2.1,p.2.2) x‖ ≤
      (p.2.2/p.2.1)*(p.2.1⁻¹)^k*|x-u|^k := by
    change ‖p.2.2/p.2.1*NonSmooth.absSlope (x-u)*(|x-u|/p.2.1)^k‖≤_
    simp only [Real.norm_eq_abs,abs_mul]
    rw [abs_of_pos (div_pos hν hw),
      abs_of_nonneg (rpow_nonneg (div_nonneg (abs_nonneg (x-u)) hw.le) k)]
    rw [show (|x-u|/p.2.1)^k=|x-u|^k*(p.2.1⁻¹)^k by
      rw [div_eq_mul_inv,mul_rpow (abs_nonneg _) (inv_nonneg.mpr hw.le)]]
    have hs := NonSmooth.abs_absSlope_le_one (x-u)
    change p.2.2/p.2.1 * |NonSmooth.absSlope (x-u)| *(|x-u|^k * (p.2.1⁻¹)^k) ≤ _
    have h := mul_le_mul_of_nonneg_left hs (div_nonneg hν.le hw.le)
    calc
      _ ≤ (p.2.2/p.2.1*1)*(|x-u|^k*(p.2.1⁻¹)^k) :=
        mul_le_mul_of_nonneg_right h (mul_nonneg (rpow_nonneg (abs_nonneg _) _) (rpow_nonneg (inv_nonneg.mpr hw.le) _))
      _ = _ := by ring
  rw [intervalIntegrable_iff] at hb ⊢
  have hm : Measurable (fun u ↦ locationScore (u,p.2.1,p.2.2) x) := by
    have hS : Measurable NonSmooth.absSlope := by
      unfold NonSmooth.absSlope
      exact Measurable.ite measurableSet_Ioi measurable_const
        (Measurable.ite measurableSet_Iio measurable_const measurable_const)
    change Measurable (fun u : ℝ ↦ p.2.2/p.2.1 * NonSmooth.absSlope (x-u) * (|x-u|/p.2.1)^(p.2.2-1))
    exact (measurable_const.mul (hS.comp (by fun_prop))).mul (by fun_prop)
  exact ((hb.const_mul ((p.2.2/p.2.1)*(p.2.1⁻¹)^k)).mono'
    hm.aestronglyMeasurable (ae_of_all _ hbound))

/-- A genuine path integral across the cusp, including intervals that
cross the observation. Only the open subinterval derivatives are used. -/
theorem location_increment_integral {p : Parameter} (hp : p∈domain) (x s t : ℝ) :
    (∫ u in s..t, locationScore (u,p.2.1,p.2.2) x) =
      logDensity x (t,p.2.1,p.2.2)-logDensity x (s,p.2.1,p.2.2) := by
  let g (u : ℝ) := locationScore (u,p.2.1,p.2.2) x
  let F (u : ℝ) := logDensity x (u,p.2.1,p.2.2)
  have hcont : Continuous F := by
    change Continuous (fun u : ℝ ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x-u|/p.2.1)^p.2.2)
    exact continuous_const.sub ((continuous_rpow_const hp.2.le).comp
      ((continuous_const.sub continuous_id).abs.div_const _))
  have hd (u : ℝ) (hu : u≠x) : HasDerivAt F (g u) u :=
    location_score_derivative (show (u,p.2.1,p.2.2)∈domain from hp) hu.symm
  have hleft (a b : ℝ) (hab : a≤b) (hbx : b≤x) : (∫ u in a..b,g u)=F b-F a :=
    intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hab hcont.continuousOn
      (fun u hu ↦ hd u (hu.2.trans_le hbx).ne) (location_score_intervalIntegrable hp x a b)
  have hright (a b : ℝ) (hab : a≤b) (hxa : x≤a) : (∫ u in a..b,g u)=F b-F a :=
    intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hab hcont.continuousOn
      (fun u hu ↦ hd u (hxa.trans_lt hu.1).ne') (location_score_intervalIntegrable hp x a b)
  have hle (a b : ℝ) (hab : a≤b) : (∫ u in a..b,g u)=F b-F a := by
    by_cases hbx : b≤x
    · exact hleft a b hab hbx
    by_cases hxa : x≤a
    · exact hright a b hab hxa
    have hax : a≤x := le_of_lt (lt_of_not_ge hxa)
    have hxb : x≤b := le_of_lt (lt_of_not_ge hbx)
    rw [← intervalIntegral.integral_add_adjacent_intervals
      (location_score_intervalIntegrable hp x a x) (location_score_intervalIntegrable hp x x b),
      hleft a x hax le_rfl,hright x b hxb le_rfl]
    ring
  change (∫ u in s..t,g u)=F t-F s
  rcases le_total s t with h | h
  · exact hle s t h
  · rw [intervalIntegral.integral_symm,hle t s h]
    ring

end Asymptotics.GedSubunit
end
