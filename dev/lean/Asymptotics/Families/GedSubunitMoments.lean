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

end Asymptotics.GedSubunit
end
