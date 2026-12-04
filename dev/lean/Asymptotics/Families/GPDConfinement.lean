module

public import Asymptotics.Families.GPDHeldShapeRegular
public import Asymptotics.Confine.Basic
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Families.GPDHeldShapeRegular
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.Endpoint.GPDJoint

noncomputable def fittedLaw (p : ℝ × ℝ) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density x p.1 p.2))

theorem fittedLaw_probability {p : ℝ × ℝ} (hp : p ∈ fitDomain) : IsProbabilityMeasure (fittedLaw p) := by
  rcases hp.2.eq_or_lt with hξ|hξ
  · have h : p.2 = -1 := hξ.symm
    refine ⟨?_⟩
    unfold fittedLaw
    rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ]
    have he : (fun x ↦ ENNReal.ofReal (density x p.1 p.2)) =
        (Icc 0 p.1).indicator (fun _ ↦ ENNReal.ofReal (1/p.1)) := by
      funext x
      by_cases hx : 0 ≤ x
      · rw [h,density_uniform hp.1 hx]
        by_cases ht : x ≤ p.1
        · rw [ite_eq_left ht,indicator_of_mem (show x ∈ Icc 0 p.1 from ⟨hx,ht⟩)]
        · rw [ite_eq_right ht,indicator_of_notMem (show x ∉ Icc 0 p.1 from fun hh ↦ ht hh.2),ENNReal.ofReal_zero]
      · rw [density,ite_eq_right (fun hh ↦ hx hh.2.1),ENNReal.ofReal_zero,
          indicator_of_notMem (show x ∉ Icc 0 p.1 from fun hh ↦ hx hh.1)]
    rw [he,lintegral_indicator measurableSet_Icc,lintegral_const,
      Measure.restrict_apply_univ,Real.volume_Icc,sub_zero]
    rw [← ENNReal.ofReal_mul (by exact one_div_nonneg.mpr hp.1.le)]
    simp [hp.1.ne']
  · have h := heldShapeLaw_density hp.1 hξ
    change heldShapeLaw p.1 p.2 = fittedLaw p at h
    rw [← h]
    unfold heldShapeLaw
    split
    · unfold negativeLaw scaledTruthLaw
      have hα : 0 < -1/p.2 := div_pos_of_neg_of_neg (by norm_num) ‹p.2 < 0›
      letI := powerBetaLaw_probability hα
      infer_instance
    · split
      · exact isProbabilityMeasure_expMeasure (one_div_pos.mpr hp.1)
      · have hpos : 0 < p.2 := lt_of_le_of_ne (le_of_not_gt ‹¬ p.2 < 0›) (Ne.symm ‹p.2 ≠ 0›)
        exact Lomax.law_isProbabilityMeasure ⟨one_div_pos.mpr hpos,div_pos hpos hp.1⟩

theorem fitted_density_integrable {p : ℝ × ℝ} (hp : p ∈ fitDomain) :
    Integrable (fun x ↦ density x p.1 p.2) := by
  letI := fittedLaw_probability hp
  have h : fittedLaw p Set.univ = 1 := measure_univ
  rw [fittedLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  exact (lintegral_ofReal_ne_top_iff_integrable (density_measurable hp.1 hp.2).aestronglyMeasurable
    (ae_of_all _ fun x ↦ density_nonneg x p.1 p.2)).mp (h ▸ ENNReal.one_ne_top)

theorem fitted_density_normalized {p : ℝ × ℝ} (hp : p ∈ fitDomain) :
    (∫ x, density x p.1 p.2) = 1 := by
  letI := fittedLaw_probability hp
  have h : fittedLaw p Set.univ = 1 := measure_univ
  rw [fittedLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  have hi := ofReal_integral_eq_lintegral_ofReal (fitted_density_integrable hp)
    (ae_of_all _ fun x ↦ density_nonneg x p.1 p.2)
  rw [h] at hi
  exact (ENNReal.ofReal_eq_ofReal_iff (integral_nonneg fun x ↦ density_nonneg x p.1 p.2) zero_le_one).mp
    (hi.trans ENNReal.ofReal_one.symm)

theorem fittedLaw_support {p : ℝ × ℝ} (hp : p ∈ fitDomain) :
    ∀ᵐ x ∂fittedLaw p, 0 < x ∧ 0 < density x p.1 p.2 := by
  unfold fittedLaw
  rw [ae_withDensity_iff_ae_restrict ((density_measurable hp.1 hp.2).ennreal_ofReal)]
  filter_upwards [ae_restrict_mem ((measurableSet_eq_fun ((density_measurable hp.1 hp.2).ennreal_ofReal) measurable_const).compl),
    (volume.ae_ne (0:ℝ)).filter_mono (ae_mono Measure.restrict_le_self)] with x hx hx0
  have hpos : 0 < density x p.1 p.2 := ENNReal.ofReal_pos.mp (pos_iff_ne_zero.mpr hx)
  have h : 0 ≤ x := by by_contra! hh; unfold density at hpos; rw [ite_eq_right (fun h ↦ hh.not_ge h.2.1)] at hpos; exact (lt_irrefl _ hpos)
  exact ⟨lt_of_le_of_ne h (Ne.symm hx0),hpos⟩

noncomputable def sqrtUpper (p : ℝ × ℝ) (x : ℝ) : ℝ :=
  sqrt (x⁻¹/density x p.1 p.2)

theorem sqrtUpper_measurable {p : ℝ × ℝ} (hp : p ∈ fitDomain) :
    Measurable (sqrtUpper p) := by
  unfold sqrtUpper
  exact continuous_sqrt.measurable.comp (measurable_id.inv.div (density_measurable hp.1 hp.2))

private theorem weighted_sqrtUpper {p : ℝ × ℝ} (hp : p ∈ fitDomain) (x : ℝ) :
    density x p.1 p.2*sqrtUpper p x = sqrt (density x p.1 p.2/x) := by
  have hf := density_nonneg x p.1 p.2
  by_cases h : density x p.1 p.2=0
  · simp [sqrtUpper,h]
  have hf' := lt_of_le_of_ne hf (Ne.symm h)
  by_cases hx : 0 < x
  · unfold sqrtUpper
    rw [sqrt_div (inv_nonneg.mpr hx.le),sqrt_div hf,sqrt_inv]
    have hsf := sqrt_pos.mpr hf'
    have hsx := sqrt_pos.mpr hx
    field_simp [hsf.ne',hsx.ne']
    nlinarith [sq_sqrt hf]
  · have hn : x⁻¹ / density x p.1 p.2 ≤ 0 := div_nonpos_of_nonpos_of_nonneg (inv_nonpos.mpr (le_of_not_gt hx)) hf
    have hn' : density x p.1 p.2/x ≤ 0 := div_nonpos_of_nonneg_of_nonpos hf (le_of_not_gt hx)
    simp [sqrtUpper,sqrt_eq_zero_of_nonpos hn,sqrt_eq_zero_of_nonpos hn']

theorem sqrtUpper_integrable {p : ℝ × ℝ} (hp : p ∈ fitDomain) :
    Integrable (sqrtUpper p) (fittedLaw p) := by
  rw [fittedLaw,integrable_withDensity_iff_integrable_smul' ((density_measurable hp.1 hp.2).ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density x p.1 p.2)).toReal • sqrtUpper p x =
      sqrt (density x p.1 p.2/x) := by
    rw [ENNReal.toReal_ofReal (density_nonneg x p.1 p.2),smul_eq_mul,weighted_sqrtUpper hp]
  simp_rw [he]
  rw [← integrableOn_univ,← @Iic_union_Ioi _ _ (1:ℝ),integrableOn_union]
  constructor
  · have hset : Iic (1:ℝ)=Iic 0 ∪ Ioc 0 1 := by
      ext x; simp only [mem_Iic,mem_union,mem_Ioc]
      constructor
      · intro h; rcases le_or_gt x 0 with hh|hh
        · exact Or.inl hh
        · exact Or.inr ⟨hh,h⟩
      · rintro (h|h)
        · linarith
        · exact h.2
    rw [hset,integrableOn_union]
    refine ⟨?_,?_⟩
    · have h : (fun x : ℝ ↦ sqrt (density x p.1 p.2/x)) =ᵐ[volume.restrict (Iic 0)] fun _ ↦ 0 := by
        filter_upwards [ae_restrict_mem measurableSet_Iic] with x hx
        exact sqrt_eq_zero_of_nonpos (div_nonpos_of_nonneg_of_nonpos (density_nonneg x p.1 p.2) hx)
      exact (integrable_zero _ _ _).congr h.symm
    · have hi := ((intervalIntegral.intervalIntegrable_rpow' (a := 0) (b := 1)
        (show -1 < (-1/2:ℝ) by norm_num)).1).const_mul (sqrt (p.1)⁻¹)
      apply hi.mono'
      · exact (continuous_sqrt.measurable.comp ((density_measurable hp.1 hp.2).div measurable_id)).aestronglyMeasurable
      · filter_upwards [ae_restrict_mem measurableSet_Ioc] with x hx
        rw [Real.norm_of_nonneg (sqrt_nonneg _)]
        have h := sqrt_le_sqrt (div_le_div_of_nonneg_right (density_le_inv_scale (x := x) (ξ := p.2) hp.1) hx.1.le)
        rw [sqrt_div (inv_nonneg.mpr hp.1.le),sqrt_eq_rpow x,div_eq_mul_inv (sqrt (p.1)⁻¹),
          ← Real.rpow_neg hx.1.le] at h
        simpa only [neg_div] using h
  · let K := max 1 p.2
    have hK : 0 < K := zero_lt_one.trans_le (le_max_left _ _)
    let a := K/(2*p.1)
    have ha : 0 < a := by dsimp [a]; exact div_pos hK (mul_pos (by norm_num) hp.1)
    let C := sqrt 2 * a^(-1/(2*K))
    have hi := (integrableOn_Ioi_rpow_of_lt (a := -1-1/(2*K))
      (c := 1) (by linarith [one_div_pos.mpr (show 0 < 2*K by positivity)]) zero_lt_one).const_mul C
    apply hi.mono'
    · exact (continuous_sqrt.measurable.comp ((density_measurable hp.1 hp.2).div measurable_id)).aestronglyMeasurable
    · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
      have hx0 : 0 < x := zero_lt_one.trans hx
      have hb := density_le_bounded_shape hx0 hp.1 hK (le_max_right 1 p.2)
      have hpow : (1+K*(x/2)/p.1)^(-1/K) ≤ (a*x)^(-1/K) := by
        apply rpow_le_rpow_of_nonpos (mul_pos ha hx0)
        · dsimp [a]; have he : K/(2*p.1)*x=K*(x/2)/p.1 := by ring
          rw [he]; linarith
        · exact div_nonpos_of_nonpos_of_nonneg (by norm_num) hK.le
      have h := sqrt_le_sqrt (div_le_div_of_nonneg_right
        (hb.trans (mul_le_mul_of_nonneg_left hpow (by positivity))) hx0.le)
      rw [Real.norm_of_nonneg (sqrt_nonneg _)]
      refine h.trans_eq ?_
      change sqrt ((2/x*(a*x)^(-1/K))/x) = C*x^(-1-1/(2*K))
      have hf : (2/x*(a*x)^(-1/K))/x = 2*(a*x)^(-1/K)/x^2 := by ring
      rw [hf,sqrt_div (by positivity),sqrt_mul (by norm_num : 0 ≤ (2:ℝ)),sqrt_sq hx0.le,
        sqrt_eq_rpow ((a*x)^(-1/K)),← rpow_mul (mul_nonneg ha.le hx0.le),Real.mul_rpow ha.le hx0.le]
      dsimp [C]
      have hE : (-1/K:ℝ)*(1/2) = -1/(2*K) := by ring
      rw [hE,div_eq_mul_inv,← Real.rpow_neg_one x]
      calc
        _ = (sqrt 2*a^(-1/(2*K)))*(x^(-1/(2*K))*x^(-1:ℝ)) := by ring
        _ = _ := by rw [← Real.rpow_add hx0]; congr 2; ring

/-- Identifiability from the right-hand density and its derivative at the
held threshold. This requires no bounded-support hypothesis on the truth. -/
theorem fitted_density_identifiable {p q : ℝ × ℝ} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain)
    (he : (fun x ↦ density x q.1 q.2) =ᵐ[fittedLaw p] fun x ↦ density x p.1 p.2) : q=p := by
  let δ := min (p.1/(2*(|p.2|+1))) (q.1/(2*(|q.2|+1)))
  have hδ : 0 < δ := by dsimp [δ]; exact lt_min (div_pos hp.1 (by positivity)) (div_pos hq.1 (by positivity))
  have hf (r : ℝ × ℝ) (hr : r ∈ fitDomain) (hδr : δ ≤ r.1/(2*(|r.2|+1)))
      (x : ℝ) (hx : x ∈ Ico 0 δ) : 0 < 1+r.2*x/r.1 := by
    have h1 := mul_le_mul_of_nonneg_right (neg_abs_le r.2) hx.1
    have h2 := (le_div_iff₀ (show 0 < 2*(|r.2|+1) by positivity)).mp (hx.2.le.trans hδr)
    have h3 : r.2*x/r.1 ≥ -1/2 := by
      apply (le_div_iff₀ hr.1).mpr
      nlinarith [hx.1,h1,h2]
    linarith
  have hfp := hf p hp (min_le_left _ _)
  have hfq := hf q hq (min_le_right _ _)
  have hs : Ico 0 δ ⊆ {x | ENNReal.ofReal (density x p.1 p.2) ≠ 0} := by
    intro x hx
    rw [Set.mem_setOf_eq]
    apply (ENNReal.ofReal_pos.mpr _).ne'
    rw [density_interior hp.1 hx.1 hp.2 (hfp x hx)]
    exact div_pos (exp_pos _) hp.1
  have he' : (fun x ↦ density x q.1 q.2) =ᵐ[volume.restrict (Ico 0 δ)] fun x ↦ density x p.1 p.2 := by
    have h := he
    change ∀ᵐ x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (density x p.1 p.2))),
      density x q.1 q.2 = density x p.1 p.2 at h
    rw [ae_withDensity_iff_ae_restrict (density_measurable hp.1 hp.2).ennreal_ofReal] at h
    exact h.filter_mono (ae_mono (Measure.restrict_mono hs le_rfl))
  have hEq (r : ℝ × ℝ) (hr : r ∈ fitDomain) (hf : ∀ x ∈ Ico 0 δ, 0 < 1+r.2*x/r.1) :
      EqOn (fun x ↦ density x r.1 r.2) (smoothDensity r.1 r.2) (Ico 0 δ) := fun x hx ↦
    density_survival hr.1 hx.1 hr.2 (hf x hx)
  have hc (r : ℝ × ℝ) (hr : r ∈ fitDomain) (hf : ∀ x ∈ Ico 0 δ, 0 < 1+r.2*x/r.1) :
      ContinuousOn (smoothDensity r.1 r.2) (Ico 0 δ) := fun x hx ↦
    (smoothDensity_continuous hr.1 hr.2 hx.1 (hf x hx)).continuousWithinAt
  have hae : smoothDensity q.1 q.2 =ᵐ[volume.restrict (Ico 0 δ)] smoothDensity p.1 p.2 := by
    filter_upwards [he',ae_restrict_mem measurableSet_Ico] with x hx hm
    exact (hEq q hq hfq hm).symm.trans (hx.trans (hEq p hp hfp hm))
  have hEq' := Measure.eqOn_Ico_of_ae_eq volume hae (hc q hq hfq) (hc p hp hfp)
  have hx0 : (0:ℝ) ∈ Ico 0 δ := ⟨le_rfl,hδ⟩
  have hh := hEq' hx0
  rw [smoothDensity_zero,smoothDensity_zero] at hh
  have hσ : q.1=p.1 := by
    have h := (div_eq_div_iff hq.1.ne' hp.1.ne').mp hh
    linarith
  have hd1 := (smoothDensity_deriv_zero hq.1 hq.2).hasDerivWithinAt (s := Ico 0 δ)
  have hd2 := (smoothDensity_deriv_zero hp.1 hp.2).hasDerivWithinAt (s := Ico 0 δ)
  have hd1' := hd1.congr_of_mem (fun x hx ↦ (hEq' hx).symm) hx0
  have hd := (hd1'.derivWithin (uniqueDiffOn_Ico _ _ _ hx0)).symm.trans
    (hd2.derivWithin (uniqueDiffOn_Ico _ _ _ hx0))
  rw [hσ] at hd
  have hξ : q.2=p.2 := by
    have h := (div_eq_div_iff (pow_ne_zero 2 hp.1.ne') (pow_ne_zero 2 hp.1.ne')).mp hd
    linarith [mul_right_cancel₀ (pow_ne_zero 2 hp.1.ne') h]
  exact Prod.ext hσ hξ

noncomputable def sqrtCriterion (p : ℝ × ℝ) (x : ℝ) (q : ℝ × ℝ) : ℝ :=
  if p=q then 1 else sqrt (density x q.1 q.2/density x p.1 p.2)

theorem criterion_truth (p : ℝ × ℝ) : (fun x ↦ sqrtCriterion p x p) = fun _ ↦ 1 := by
  funext x; simp [sqrtCriterion]

theorem sqrtCriterion_bound {p q : ℝ × ℝ} (hq : q ∈ fitDomain) {x : ℝ} (hx : 0 < x)
    (hf : 0 < density x p.1 p.2) :
    sqrt (density x q.1 q.2/density x p.1 p.2) ≤ sqrtUpper p x :=
  sqrt_le_sqrt (div_le_div_of_nonneg_right (density_le_inv_excess hx hq.1) hf.le)

theorem fitted_sqrt_ratio_gap {p q : ℝ × ℝ} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain) (hne : q≠p) :
    (∫ x, sqrt (density x q.1 q.2/density x p.1 p.2) ∂fittedLaw p) < 1 := by
  let ν := fittedLaw p
  letI := fittedLaw_probability hp
  let r : ℝ → ℝ := fun x ↦ density x q.1 q.2/density x p.1 p.2
  let t : ℝ → ℝ := fun x ↦ sqrt (r x)
  have hr0 (x : ℝ) : 0 ≤ r x := div_nonneg (density_nonneg _ _ _) (density_nonneg _ _ _)
  have hrm : Measurable r := (density_measurable hq.1 hq.2).div (density_measurable hp.1 hp.2)
  have hweighted (x : ℝ) : ‖density x p.1 p.2 * r x‖ ≤ density x q.1 q.2 := by
    rw [Real.norm_of_nonneg (mul_nonneg (density_nonneg _ _ _) (hr0 x))]
    dsimp [r]
    by_cases h : density x p.1 p.2 = 0
    · rw [h,zero_mul]; exact density_nonneg _ _ _
    · rw [mul_div_cancel₀ _ h]
  have hwi : Integrable (fun x ↦ density x p.1 p.2*r x) :=
    (fitted_density_integrable hq).mono' ((density_measurable hp.1 hp.2).mul hrm).aestronglyMeasurable
      (ae_of_all _ hweighted)
  have hri : Integrable r ν := by
    unfold ν fittedLaw
    rw [integrable_withDensity_iff_integrable_smul' (density_measurable hp.1 hp.2).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa only [ENNReal.toReal_ofReal (density_nonneg _ _ _),smul_eq_mul] using hwi
  have hr : (∫ x, r x ∂ν) ≤ 1 := by
    unfold ν fittedLaw
    rw [integral_withDensity_eq_integral_toReal_smul (density_measurable hp.1 hp.2).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (density_nonneg _ _ _),smul_eq_mul]
    rw [← fitted_density_normalized hq]
    exact integral_mono hwi (fitted_density_integrable hq) fun x ↦
      (le_abs_self _).trans (hweighted x)
  have ht0 (x : ℝ) : 0 ≤ t x := sqrt_nonneg _
  have ht2 (x : ℝ) : t x^2=r x := sq_sqrt (hr0 x)
  have ht_le (x : ℝ) : 2*t x ≤ r x+1 := by nlinarith [ht2 x,sq_nonneg (t x-1)]
  have htm : Measurable t := continuous_sqrt.measurable.comp hrm
  have hti : Integrable t ν := by
    apply (hri.add (integrable_const 1)).mono_nonneg htm.aestronglyMeasurable (ae_of_all _ ht0)
    exact ae_of_all _ fun x ↦ by change t x ≤ r x+1; linarith [ht_le x,ht0 x]
  by_contra! hbad
  let d : ℝ → ℝ := fun x ↦ r x+1-2*t x
  have hd0 (x : ℝ) : 0 ≤ d x := by dsimp [d]; linarith [ht_le x]
  have hdi : Integrable d ν := (hri.add (integrable_const 1)).sub (hti.const_mul 2)
  have hdz : (∫ x, d x ∂ν)=0 := by
    apply le_antisymm _ (integral_nonneg hd0)
    change (∫ x, (r+(fun _ : ℝ ↦ (1:ℝ))) x - 2*t x ∂ν) ≤ 0
    rw [integral_sub (hri.add (integrable_const 1)) (hti.const_mul 2)]
    change (∫ x, r x+(1:ℝ) ∂ν)-(∫ x, 2*t x ∂ν) ≤ 0
    rw [integral_add hri (integrable_const 1),integral_const,integral_const_mul]
    simp only [probReal_univ,smul_eq_mul,one_mul]
    change 1 ≤ ∫ x, t x ∂ν at hbad
    linarith
  have hh := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hd0) hdi).mp hdz
  have he : (fun x ↦ density x q.1 q.2) =ᵐ[ν] fun x ↦ density x p.1 p.2 := by
    filter_upwards [hh,fittedLaw_support hp] with x hx hxp
    have hdx : d x=0 := hx
    have ht : t x=1 := by
      have hs : (t x-1)^2=0 := by dsimp [d] at hdx; nlinarith [ht2 x]
      nlinarith
    have hrr : r x=1 := by rw [← ht2 x,ht]; norm_num
    exact (div_eq_iff hxp.2.ne').mp hrr |>.trans (one_mul _)
  exact hne (fitted_density_identifiable hp hq he)

theorem fitted_compact_sqrt_separation {p : ℝ × ℝ} (hp : p ∈ fitDomain) {lo : ℝ} (hlo : 0 < lo)
    (K : Set (ℝ × ℝ)) (hK : ∀ p ∈ K, lo ≤ p.1 ∧ p ∈ fitDomain)
    {θ : ℝ × ℝ} (hθ : θ ∈ K) (hne : θ ≠ p) :
    ∃ U : Set (ℝ × ℝ), ∃ g : ℝ → ℝ, IsOpen U ∧ θ ∈ U ∧ Measurable g ∧
      Integrable g (fittedLaw p) ∧
      (∀ q ∈ K ∩ U, ∀ x, 0 < x → 0 < density x p.1 p.2 →
        Real.sqrt (density x q.1 q.2/density x p.1 p.2) ≤ g x) ∧
      (∫ x, g x ∂fittedLaw p) < 1 := by
  let U (n : ℕ) := Metric.ball θ (1/((n:ℝ)+1))
  let e (n : ℕ) (x : ℝ) := sSup ((fun p : ℝ × ℝ ↦ density (max x 0) p.1 p.2) '' (K ∩ U n))
  have hθU (n : ℕ) : θ ∈ K ∩ U n := ⟨hθ,Metric.mem_ball_self (by positivity)⟩
  have hnonempty (n : ℕ) (x : ℝ) :
      ((fun p : ℝ × ℝ ↦ density (max x 0) p.1 p.2) '' (K ∩ U n)).Nonempty :=
    ⟨_,mem_image_of_mem _ (hθU n)⟩
  have hbd (n : ℕ) (x : ℝ) :
      BddAbove ((fun p : ℝ × ℝ ↦ density (max x 0) p.1 p.2) '' (K ∩ U n)) := by
    refine ⟨lo⁻¹,?_⟩
    rintro z ⟨p,hp,rfl⟩
    have h := hK p hp.1
    exact (density_le_inv_scale h.2.1).trans ((inv_le_inv₀ h.2.1 hlo).mpr h.1)
  have hle (n : ℕ) (x : ℝ) (p : ℝ × ℝ) (hp : p ∈ K ∩ U n) :
      density (max x 0) p.1 p.2 ≤ e n x :=
    le_csSup (hbd n x) (mem_image_of_mem _ hp)
  have he0 (n : ℕ) (x : ℝ) : 0 ≤ e n x :=
    (density_nonneg _ _ _).trans (hle n x θ (hθU n))
  have heb (n : ℕ) (x : ℝ) : e n x ≤ lo⁻¹ := by
    apply csSup_le (hnonempty n x)
    rintro z ⟨p,hp,rfl⟩
    have h := hK p hp.1
    exact (density_le_inv_scale h.2.1).trans ((inv_le_inv₀ h.2.1 hlo).mpr h.1)
  have hea (n : ℕ) : Antitone (e n) := by
    intro x y hxy
    apply csSup_le (hnonempty n y)
    rintro z ⟨p,hp,rfl⟩
    have h := (hK p hp.1).2
    exact (density_antitone_nonneg h.1 h.2 (le_max_right _ _) (max_le_max_right 0 hxy)).trans
      (hle n x p hp)
  have hlim (x : ℝ) (hx : 0 < x) : Tendsto (fun n ↦ e n x) atTop (𝓝 (density x θ.1 θ.2)) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hev := density_eventually_upper hx (hK θ hθ).2.1 (hK θ hθ).2.2 (show 0 < ε/2 from by linarith)
    obtain ⟨ρ,hρ,hρsub⟩ := Metric.mem_nhds_iff.mp hev
    have hrad : Tendsto (fun n : ℕ ↦ 1/((n:ℝ)+1)) atTop (𝓝 0) := by
      have hnat : Tendsto (fun n : ℕ ↦ ((n+1:ℕ):ℝ)) atTop atTop :=
        tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
      have hh := hnat.inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ (((n+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh
      simpa [one_div,Nat.cast_add,Nat.cast_one] using hh
    filter_upwards [hrad.eventually (Iio_mem_nhds hρ)] with n hn
    have hupper : e n x ≤ density x θ.1 θ.2+ε/2 := by
      apply csSup_le (hnonempty n x)
      rintro z ⟨p,hp,rfl⟩
      have hpball : p ∈ Metric.ball θ ρ :=
        Metric.ball_subset_ball hn.le hp.2
      have hh := hρsub hpball (hK p hp.1).2
      simpa only [max_eq_left hx.le] using hh
    have hlower : density x θ.1 θ.2 ≤ e n x := by
      simpa only [max_eq_left hx.le] using hle n x θ (hθU n)
    rw [Real.dist_eq,abs_of_nonneg (sub_nonneg.mpr hlower)]
    linarith
  let q (n : ℕ) (x : ℝ) := Real.sqrt (e n x/density x p.1 p.2)
  have hqm (n : ℕ) : Measurable (q n) :=
    Real.continuous_sqrt.measurable.comp ((hea n).measurable.div (density_measurable hp.1 hp.2))
  let ν := fittedLaw p
  letI := fittedLaw_probability hp
  have hbound := sqrtUpper_integrable hp
  have hqbound (n : ℕ) : ∀ᵐ x ∂ν, ‖q n x‖ ≤ sqrtUpper p x := by
    filter_upwards [fittedLaw_support hp] with x hx
    have hh : e n x ≤ x⁻¹ := by
      apply csSup_le (hnonempty n x)
      rintro z ⟨r,hr,rfl⟩
      rw [max_eq_left hx.1.le]
      exact density_le_inv_excess hx.1 (hK r hr.1).2.1
    rw [Real.norm_of_nonneg (Real.sqrt_nonneg _)]
    exact Real.sqrt_le_sqrt (div_le_div_of_nonneg_right hh hx.2.le)
  have hqlim : ∀ᵐ x ∂ν, Tendsto (fun n ↦ q n x) atTop
      (𝓝 (Real.sqrt (density x θ.1 θ.2/density x p.1 p.2))) := by
    filter_upwards [fittedLaw_support hp] with x hx
    exact Real.continuous_sqrt.continuousAt.tendsto.comp ((hlim x hx.1).div_const _)
  have hlimit := tendsto_integral_of_dominated_convergence
    (sqrtUpper p) (fun n ↦ (hqm n).aestronglyMeasurable)
    hbound hqbound hqlim
  have hstrict := fitted_sqrt_ratio_gap hp (hK θ hθ).2 hne
  obtain ⟨n,hn⟩ := (hlimit.eventually (Iio_mem_nhds hstrict)).exists
  refine ⟨U n,q n,Metric.isOpen_ball,(hθU n).2,hqm n,
    hbound.mono' (hqm n).aestronglyMeasurable (hqbound n),?_,hn⟩
  intro r hr x hx hx1
  apply Real.sqrt_le_sqrt
  apply div_le_div_of_nonneg_right _ hx1.le
  simpa only [max_eq_left hx.le] using hle n x r hr

private noncomputable def escapeUpper (p : ℝ × ℝ) (n : ℕ) (x : ℝ) : ℝ :=
  if x ∈ Icc (1/((n:ℝ)+1)) ((n:ℝ)+1) then exp (-(n:ℝ)/2)*sqrtUpper p x else sqrtUpper p x

private theorem escapeUpper_measurable {p : ℝ × ℝ} (hp : p ∈ fitDomain) (n : ℕ) :
    Measurable (escapeUpper p n) :=
  ((sqrtUpper_measurable hp).const_mul _).ite measurableSet_Icc (sqrtUpper_measurable hp)

private theorem escapeUpper_bound (p : ℝ × ℝ) (n : ℕ) (x : ℝ) :
    ‖escapeUpper p n x‖ ≤ sqrtUpper p x := by
  unfold escapeUpper
  have hn : 0 ≤ (n:ℝ) := Nat.cast_nonneg _
  have hx : 0 ≤ sqrtUpper p x := sqrt_nonneg _
  split
  · rw [Real.norm_of_nonneg (mul_nonneg (exp_pos _).le hx)]
    exact (mul_le_mul_of_nonneg_right (exp_le_one_iff.mpr (by linarith : -(n:ℝ)/2 ≤ 0)) hx).trans_eq (one_mul _)
  · rw [Real.norm_of_nonneg hx]

private theorem escapeUpper_integral_limit {p : ℝ × ℝ} (hp : p ∈ fitDomain) :
    Tendsto (fun n ↦ ∫ x, escapeUpper p n x ∂fittedLaw p) atTop (𝓝 0) := by
  have h := tendsto_integral_of_dominated_convergence (f := fun _ : ℝ ↦ (0:ℝ)) (sqrtUpper p)
    (fun n ↦ (escapeUpper_measurable hp n).aestronglyMeasurable)
    (sqrtUpper_integrable hp) (fun n ↦ ae_of_all _ (escapeUpper_bound p n)) ?_
  · simpa using h
  · filter_upwards [fittedLaw_support hp] with x hx
    have hn0 : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
    have hnat : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
      tendsto_atTop_add_const_right atTop 1 hn0
    have hinv : Tendsto (fun n : ℕ ↦ 1/((n:ℝ)+1)) atTop (𝓝 0) := by
      have hh := hnat.inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)⁻¹) atTop (𝓝 0) at hh
      simpa only [one_div] using hh
    have hmem : ∀ᶠ n : ℕ in atTop, x ∈ Icc (1/((n:ℝ)+1)) ((n:ℝ)+1) :=
      (hinv.eventually (Iio_mem_nhds hx.1)).and (hnat.eventually_ge_atTop x) |>.mono
        fun n hn ↦ ⟨hn.1.le,hn.2⟩
    have hneg : Tendsto (fun n : ℕ ↦ -(n:ℝ)/2) atTop atBot := by
      have hh : Tendsto (fun n : ℕ ↦ -(n:ℝ)) atTop atBot := tendsto_neg_atTop_atBot.comp hn0
      exact hh.atBot_div_const (by norm_num)
    have hlim := (tendsto_exp_atBot.comp hneg).mul_const (sqrtUpper p x)
    apply (show Tendsto (fun n : ℕ ↦ exp (-(n:ℝ)/2)*sqrtUpper p x) atTop (𝓝 0) by simpa using hlim).congr'
    filter_upwards [hmem] with n hn
    exact (if_pos hn).symm

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem fitted_confines {p : ℝ × ℝ} (hp : p ∈ fitDomain) (s : IIDSample P (fittedLaw p)) :
    ∃ (K : Set (ℝ × ℝ)) (lo : ℝ), IsCompact K ∧ 0 < lo ∧
      (∀ q ∈ K, lo ≤ q.1 ∧ q ∈ fitDomain) ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap s (sqrtCriterion p) p) (fitDomain \ K) δ := by
  letI := fittedLaw_probability hp
  obtain ⟨n,hn⟩ := ((escapeUpper_integral_limit hp).eventually (Iio_mem_nhds one_pos)).exists
  let b : ℝ := (n:ℝ)+1
  have hb : 0 < b := by dsimp [b]; positivity
  obtain ⟨l,h,k,hl,hh,hk,he⟩ := escape_envelope (show 0 < 1/b^2 by positivity) n
  let lo := min (b*l) p.1
  let hi := max (b*h) p.1
  let top := max k p.2
  let K := Icc lo hi ×ˢ Icc (-1) top
  have hlo : 0 < lo := lt_min (mul_pos hb hl) hp.1
  have hpK : p ∈ K := ⟨⟨min_le_right _ _,le_max_right _ _⟩,⟨hp.2,le_max_right _ _⟩⟩
  refine ⟨K,lo,isCompact_Icc.prod isCompact_Icc,hlo,fun q hq ↦
    ⟨hq.1.1,⟨hlo.trans_le hq.1.1,hq.2.1⟩⟩,hpK,?_⟩
  apply excludes_of_envelope s (g := escapeUpper p n)
    (by rw [criterion_truth]; exact measurable_const)
    (by rw [criterion_truth]; exact integrable_const _)
    (escapeUpper_measurable hp n)
    ((sqrtUpper_integrable hp).mono' (escapeUpper_measurable hp n).aestronglyMeasurable
      (ae_of_all _ (escapeUpper_bound p n))) _ _
  · filter_upwards [fittedLaw_support hp] with x hx q hq
    have hne : p ≠ q := fun h ↦ hq.2 (h ▸ hpK)
    rw [sqrtCriterion,if_neg hne]
    by_cases hx' : x ∈ Icc (1/b) b
    · have hesc : q.1/b < l ∨ h < q.1/b ∨ k < q.2 := by
        by_contra! hh'
        have h₁ : b*l ≤ q.1 := by linarith [(le_div_iff₀ hb).mp hh'.1]
        have h₂ : q.1 ≤ b*h := by linarith [(div_le_iff₀ hb).mp hh'.2.1]
        exact hq.2 ⟨⟨(min_le_left _ _).trans h₁,h₂.trans (le_max_left _ _)⟩,
          ⟨hq.1.2,hh'.2.2.trans (le_max_left _ _)⟩⟩
      have hx1 : 1/b^2 ≤ x/b := (le_div_iff₀ hb).mpr (by
        have h := hx'.1
        rw [show 1/b^2*b=1/b by field_simp]
        exact h)
      have hx2 : x/b ≤ 1 := (div_le_iff₀ hb).mpr (by simpa using hx'.2)
      have hh' := he (x/b) (q.1/b) q.2 hx1 hx2 (div_pos hq.1.1 hb) hesc
      have hscale := density_scale_equiv (c := b) (x := x/b) (σ := q.1/b) (ξ := q.2) hb
      rw [mul_div_cancel₀ _ hb.ne',mul_div_cancel₀ _ hb.ne'] at hscale
      have hden : density x q.1 q.2 ≤ exp (-(n:ℝ))/x := by
        rw [hscale]
        exact (div_le_div_of_nonneg_right hh' hb.le).trans_eq (by field_simp [hx.1.ne'])
      have hs := sqrt_le_sqrt (div_le_div_of_nonneg_right hden hx.2.le)
      rw [escapeUpper,if_pos hx']
      refine hs.trans_eq ?_
      unfold sqrtUpper
      rw [show exp (-(n:ℝ))/x/density x p.1 p.2 =
        exp (-(n:ℝ))*(x⁻¹/density x p.1 p.2) by ring,sqrt_mul (exp_pos _).le]
      rw [sqrt_eq_rpow (exp (-(n:ℝ))),Real.rpow_def_of_pos (exp_pos _),log_exp]
      ring
    · rw [escapeUpper,if_neg hx']
      exact sqrtCriterion_bound hq.1 hx.1 hx.2
  · rw [criterion_truth,integral_const,probReal_univ,one_smul]
    exact hn

theorem fitted_excludes_away {p : ℝ × ℝ} (hp : p ∈ fitDomain)
    (s : IIDSample P (fittedLaw p)) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s (sqrtCriterion p) p) {q | q ∈ fitDomain ∧ ε ≤ dist q p} δ := by
  letI := fittedLaw_probability hp
  obtain ⟨K,lo,hK,hlo,hKsub,hpK,d,hd,hE⟩ := fitted_confines hp s
  let A := K ∩ {q | ε ≤ dist q p}
  have hAc : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  obtain ⟨b,hb,hB⟩ : ∃ b > 0, Excludes P (meanGap s (sqrtCriterion p) p) A b := by
    apply compact_excludes s hAc (show A ⊆ K from inter_subset_left)
      (by rw [criterion_truth]; exact measurable_const)
      (by rw [criterion_truth]; exact integrable_const _)
    intro z hz
    have hne : z ≠ p := by
      intro h
      have hh := hz.2
      change ε ≤ dist z p at hh
      rw [h,dist_self] at hh
      linarith
    obtain ⟨U,g,hU,hzU,hmg,hig,hb,hgap⟩ :=
      fitted_compact_sqrt_separation hp hlo K hKsub hz.1 hne
    refine ⟨U \ {p},g,hU.inter isClosed_singleton.isOpen_compl,⟨hzU,hne⟩,hmg,hig,?_,?_⟩
    · filter_upwards [fittedLaw_support hp] with x hx q hq
      have hneq : p ≠ q := Ne.symm hq.2.2
      rw [sqrtCriterion,if_neg hneq]
      exact hb q ⟨hq.1,hq.2.1⟩ x hx.1 hx.2
    · rw [criterion_truth,integral_const,probReal_univ,one_smul]
      exact hgap
  refine ⟨min d b,lt_min hd hb,(hE.union hB).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ K
  · exact Or.inr ⟨h,hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

theorem fitted_sqrt_ratio_sum {n : ℕ} (x : Fin n → ℝ) {p q : ℝ × ℝ} (hp : p ∈ fitDomain)
    (htruth : ∀ i, 0 < density (x i) p.1 p.2) (hmax : fitLikelihood x p ≤ fitLikelihood x q) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density (x i) q.1 q.2/density (x i) p.1 p.2) := by
  have hc : (∏ i, density (x i) p.1 p.2) ≤ ∏ i, density (x i) q.1 q.2 := hmax
  have hposq : ∀ i, 0 < density (x i) q.1 q.2 := by
    intro i
    have hpos := lt_of_lt_of_le (Finset.prod_pos (fun i _ ↦ htruth i)) hc
    by_contra! hnot
    have hz := le_antisymm hnot (density_nonneg _ _ _)
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hz] at hpos
    exact (lt_irrefl _ hpos)
  have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ htruth i) hc
  rw [Real.log_prod (fun i _ ↦ (htruth i).ne'),Real.log_prod (fun i _ ↦ (hposq i).ne')] at hlog
  let R (i : Fin n) := Real.sqrt (density (x i) q.1 q.2/density (x i) p.1 p.2)
  have hq (i : Fin n) : 0 < R i := Real.sqrt_pos.mpr (div_pos (hposq i) (htruth i))
  have hl (i : Fin n) : Real.log (R i) =
      (Real.log (density (x i) q.1 q.2) - Real.log (density (x i) p.1 p.2))/2 := by
    unfold R
    rw [Real.log_sqrt (div_nonneg (hposq i).le (htruth i).le),
      Real.log_div (hposq i).ne' (htruth i).ne']
  have hsum : 0 ≤ ∑ i, Real.log (R i) := by
    simp_rw [hl, div_eq_mul_inv, ← Finset.sum_mul, Finset.sum_sub_distrib]
    positivity
  have hh := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ Real.log_le_sub_one_of_pos (hq i))
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hh
  change (n:ℝ) ≤ ∑ i, R i
  linarith

/-- Full fit-domain maximization in probability, for the actual product
likelihood (whose value is zero at support violations). -/
def ProductFitsInProbability (s : IIDSample P (fittedLaw p)) (S : Set (ℝ × ℝ))
    (m : EstimatorSequence Ω (ℝ × ℝ)) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ S ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω))}) atTop (𝓝 0)

theorem fitted_consistent_slice {p : ℝ × ℝ} (hp : p ∈ fitDomain)
    (s : IIDSample P (fittedLaw p)) {S : Set (ℝ × ℝ)}
    (hS : S ⊆ fitDomain) (hpS : p ∈ S)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : ProductFitsInProbability s S m) :
    Consistent P m.estimate p := by
  letI := fittedLaw_probability hp
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < density (s.obs i ω) p.1 p.2 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x : ℝ ↦ 0 < density x p.1 p.2)
      (measurable_const.lt (density_measurable hp.1 hp.2))).mpr
      ((fittedLaw_support hp).mono fun _ hx ↦ hx.2)
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,hb⟩ := fitted_excludes_away hp s ε hε
  let E : Set Ω := {ω | ∀ i, 0 < density (s.obs i ω) p.1 p.2}
  have hE : P Eᶜ = 0 := mem_ae_iff.mp hsupp
  have hbad : ∀ᶠ n : ℕ in atTop, P {ω | ε ≤ dist (m.estimate n ω) p} ≤
      P (G n)ᶜ + P {ω | ¬ (m.estimate n ω ∈ S ∧
        IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω))} := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    refine (measure_mono (t := (G n)ᶜ ∪ {ω | ¬ (m.estimate n ω ∈ S ∧
        IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω))} ∪ Eᶜ) ?_).trans
      ((measure_union_le _ _).trans (by rw [hE,add_zero]; exact measure_union_le _ _))
    intro ω hω
    by_contra h
    simp only [mem_union,mem_compl_iff,not_or,not_not,mem_setOf_eq] at h
    change ε ≤ dist (m.estimate n ω) p at hω
    have hq : m.estimate n ω ∈ fitDomain := hS h.1.2.1
    have hd := hb n ω h.1.1 (m.estimate n ω) ⟨hq,hω⟩
    have hcompare : fitLikelihood (fun i : Fin n ↦ s.obs i ω) p ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) := h.1.2.2 hpS
    have hsum := fitted_sqrt_ratio_sum (fun i : Fin n ↦ s.obs i ω) hp (fun i ↦ h.2 i)
      hcompare
    have hne : p ≠ m.estimate n ω := by
      intro he
      rw [← he,dist_self] at hω
      linarith
    have hmean : empiricalMean s (fun _ ↦ (1:ℝ)) n ω ≤
        empiricalMean s (fun x ↦ sqrtCriterion p x (m.estimate n ω)) n ω := by
      unfold empiricalMean
      simp only [smul_eq_mul,sqrtCriterion,if_neg hne,← Fin.sum_univ_eq_sum_range,
        Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one]
      exact mul_le_mul_of_nonneg_left hsum (by positivity)
    rw [meanGap,criterion_truth] at hd
    linarith
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa [ProductFitsInProbability,add_zero] using hG.add hm)
    (Eventually.of_forall fun _ ↦ bot_le) hbad

theorem fitted_consistent {p : ℝ × ℝ} (hp : p ∈ fitDomain)
    (s : IIDSample P (fittedLaw p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ProductFitsInProbability s fitDomain m) : Consistent P m.estimate p :=
  fitted_consistent_slice hp s (fun _ h ↦ h) hp m hm

end Asymptotics.Endpoint.GPDJoint
