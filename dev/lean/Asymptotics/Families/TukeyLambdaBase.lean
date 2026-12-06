module

public import UnivariateML.Family.AE10TukeyLambda
public import UnivariateML.Family.TL3HeldMu
public import Asymptotics.Families.StudentNuisance
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.TL3HeldMu
import all UnivariateML.Family.LocScaleTukeyLambda
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Support-aware Tukey lambda density and the whole-line chart -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory Classical
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.LocScaleTukeyLambda (weight)
open UnivariateML.AE10TukeyLambda (interiorCDF interiorLogDensity)
open UnivariateML.TLHeldScale (Q)

abbrev V := EuclideanSpace ℝ (Fin 3)

-- Reported order: location, scale, shape.
def wideDomain : Set V := {p | 0<p 1 ∧ p 2≤1}

def fitDomain : Set V := {p | 0<p 1 ∧ p 2∈Icc (-1:ℝ) 1}
def domain : Set V := {p | 0<p 1 ∧ p 2∈Ioo (-1:ℝ) 0}

theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_Ioo.preimage (PiLp.continuous_apply 2 _ 2))

noncomputable def physical (p : V) (u : ℝ) := p 0+p 1*Q (p 2) u
noncomputable def density (x : ℝ) (p : V) : ℝ :=
  if p 2=1 then
    if |x-p 0|≤p 1 then 1/(2*p 1) else 0
  else if ∃ u∈Ioo (0:ℝ) 1, Q (p 2) u=(x-p 0)/p 1 then
    weight (p 2) (interiorCDF (p 2,(x-p 0)/p 1))/p 1
  else 0

noncomputable def logDensity (x : ℝ) (p : V) := interiorLogDensity (p 2) (p 0) (p 1) x
noncomputable def logE (x : ℝ) (p : V) : EReal :=
  if density x p=0 then ⊥ else (log (density x p) : EReal)

theorem physical_deriv {p : V} {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    HasDerivAt (physical p) (p 1*(u^(p 2-1)+(1-u)^(p 2-1))) u := by
  exact ((UnivariateML.AE10TukeyLambda.quantile_deriv (l:=p 2) hu).const_mul (p 1)).const_add (p 0)

theorem physical_inj {p : V} (hs : 0<p 1) : InjOn (physical p) (Ioo 0 1) := by
  intro a ha b hb he
  apply (UnivariateML.AE10TukeyLambda.quantile_strictMono (p 2)).injOn ha hb
  unfold physical at he
  exact mul_left_cancel₀ hs.ne' (add_left_cancel he)

theorem physical_covers {p : V} (hs : 0<p 1) (hl : p 2≤0) :
    physical p '' Ioo 0 1=univ := by
  apply eq_univ_of_forall
  intro x
  obtain ⟨u,hu,he⟩ := UnivariateML.TLHeldScale.nonpositive_quantile_surjective hl ((x-p 0)/p 1)
  exact ⟨u,hu,by unfold physical; rw [he]; field_simp [hs.ne']; ring⟩

theorem density_on_graph_wide {p : V} (hp : p∈wideDomain) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    density (physical p u) p=weight (p 2) u/p 1 := by
  have hs := hp.1
  have he : Q (p 2) u=(physical p u-p 0)/p 1 := by
    unfold physical
    rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hs.ne']
  by_cases hl : p 2=1
  · have hQ : Q (p 2) u=2*u-1 := by rw [hl]; simp [Q,UnivariateML.LocScaleTukeyLambda.quantile]; ring
    have h : |physical p u-p 0|≤p 1 := by
      rw [physical,add_sub_cancel_left,hQ,abs_mul,abs_of_pos hs]
      exact mul_le_of_le_one_right hs.le (abs_le.mpr ⟨by linarith [hu.1],by linarith [hu.2]⟩)
    simp [density,hl,h,weight]; ring
  · have hex : ∃ v∈Ioo (0:ℝ) 1, Q (p 2) v=(physical p u-p 0)/p 1 := ⟨u,hu,he⟩
    rw [density,if_neg hl,if_pos hex,
      UnivariateML.AE10TukeyLambda.interiorCDF_eq hu he]

theorem fit_wide {p : V} (hp : p∈fitDomain) : p∈wideDomain := ⟨hp.1,hp.2.2⟩

theorem density_on_graph {p : V} (hp : p∈fitDomain) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    density (physical p u) p=weight (p 2) u/p 1 := density_on_graph_wide (fit_wide hp) hu

theorem density_graph_pos {p : V} (hp : p∈fitDomain) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    0<density (physical p u) p := by
  rw [density_on_graph hp hu,UnivariateML.AE10TukeyLambda.weight_eq_jac hu]
  exact div_pos (inv_pos.mpr (UnivariateML.AE10TukeyLambda.jac_pos hu)) hp.1

theorem truth_density_pos {p : V} (hp : p∈domain) (x : ℝ) : 0<density x p := by
  have hf : p∈fitDomain := ⟨hp.1,hp.2.1.le,hp.2.2.le.trans (by norm_num)⟩
  obtain ⟨u,hu,rfl⟩ : x∈physical p '' Ioo 0 1 := by rw [physical_covers hp.1 hp.2.2.le]; trivial
  exact density_graph_pos hf hu

theorem logDensity_eq {p : V} (hp : p∈domain) (x : ℝ) : logDensity x p=log (density x p) := by
  have hf : p∈fitDomain := ⟨hp.1,hp.2.1.le,hp.2.2.le.trans (by norm_num)⟩
  obtain ⟨u,hu,rfl⟩ : x∈physical p '' Ioo 0 1 := by rw [physical_covers hp.1 hp.2.2.le]; trivial
  rw [density_on_graph hf hu]
  exact UnivariateML.AE10TukeyLambda.interior_logDensity_eq hp.1 hu (by
    change Q (p 2) u = (physical p u-p 0)/p 1
    unfold physical; rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hp.1.ne'])

theorem log_analytic {p : V} (hp : p∈domain) (x : ℝ) : AnalyticAt ℝ (logDensity x) p := by
  obtain ⟨u,hu,he⟩ := UnivariateML.TLHeldScale.nonpositive_quantile_surjective hp.2.2.le ((x-p 0)/p 1)
  have h := UnivariateML.AE10TukeyLambda.interior_logDensity_analytic hp.1 hu he
  have hj (i : Fin 3) : AnalyticAt ℝ (fun q : V ↦ q i) p :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).analyticAt _
  have ha : AnalyticAt ℝ (fun q : V ↦ (q 2,q 0,q 1,x)) p :=
    (hj 2).prod ((hj 0).prod ((hj 1).prod analyticAt_const))
  exact h.comp (f := fun q : V ↦ (q 2,q 0,q 1,x)) (x := p) ha

theorem weight_radial {l u : ℝ} (hl : l∈Icc (-1:ℝ) 1) (hu : u∈Icc (0:ℝ) 1) :
    weight l u≤513/(1+(Q l u)^2) := by
  have h := UnivariateML.TL3HeldMu.fitted_radial_square hl hu
  rw [sq_abs] at h
  have hw := UnivariateML.TL3HeldMu.fitted_weight_bounds hl.2 hu
  apply (le_div_iff₀ (by positivity : 0<1+(Q l u)^2)).mpr
  nlinarith [hw.2]

theorem density_radial {p : V} (hp : p∈fitDomain) (x : ℝ) :
    density x p≤513/(p 1*(1+((x-p 0)/p 1)^2)) := by
  have hs := hp.1
  by_cases hl : p 2=1
  · by_cases hx : |x-p 0|≤p 1
    · rw [density,if_pos hl,if_pos hx]
      have h : |(x-p 0)/p 1|≤1 := by rw [abs_div,abs_of_pos hs]; exact (div_le_one hs).mpr hx
      have hh := pow_le_pow_left₀ (abs_nonneg _) h 2
      rw [sq_abs] at hh
      apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
      nlinarith
    · rw [density,if_pos hl,if_neg hx]; positivity
  · by_cases he : ∃ u∈Ioo (0:ℝ) 1, Q (p 2) u=(x-p 0)/p 1
    · obtain ⟨u,hu,huq⟩ := he
      rw [density,if_neg hl,if_pos (show ∃ v∈Ioo (0:ℝ) 1, Q (p 2) v=(x-p 0)/p 1 from ⟨u,hu,huq⟩),UnivariateML.AE10TukeyLambda.interiorCDF_eq hu huq]
      have h := weight_radial hp.2 (Ioo_subset_Icc_self hu)
      rw [huq] at h
      exact (div_le_div_of_nonneg_right h hs.le).trans_eq (by rw [div_div, mul_comm (1+((x-p 0)/p 1)^2)])
    · rw [density,if_neg hl,if_neg he]; positivity

theorem positive_shape_off_support {p : V} (hp : p∈fitDomain) (hl : 0<p 2)
    {x : ℝ} (hx : p 1/p 2 < |x-p 0|) : density x p=0 := by
  by_cases h1 : p 2=1
  · rw [density,if_pos h1,if_neg]
    rw [h1,div_one] at hx
    exact not_le.mpr hx
  · rw [density,if_neg h1,if_neg]
    rintro ⟨u,hu,he⟩
    have hb := UnivariateML.LocScaleTukeyLambda.quantile_bounds hl (Ioo_subset_Icc_self hu)
    have hQ : Q (p 2) u=UnivariateML.LocScaleTukeyLambda.quantile (p 2) u := by simp [Q,hl.ne']
    rw [← hQ,he] at hb
    have h : |(x-p 0)/p 1|≤1/p 2 := abs_le.mpr ⟨by rw [← neg_div]; exact hb.1,hb.2⟩
    rw [abs_div,abs_of_pos hp.1] at h
    have hh := (div_le_iff₀ hp.1).mp h
    exact hx.not_ge (by convert hh using 1 <;> ring)

theorem truth_fit {p : V} (hp : p∈domain) : p∈fitDomain :=
  ⟨hp.1,hp.2.1.le,hp.2.2.le.trans (by norm_num)⟩

theorem density_nonneg_wide {p : V} (hp : p∈wideDomain) (x : ℝ) : 0≤density x p := by
  classical
  by_cases h : p 2=1
  · by_cases hx : |x-p 0|≤p 1
    · rw [density,if_pos h,if_pos hx]; positivity [hp.1]
    · rw [density,if_pos h,if_neg hx]
  · by_cases he : ∃ u∈Ioo (0:ℝ) 1, Q (p 2) u=(x-p 0)/p 1
    · obtain ⟨u,hu,heq⟩ := he
      rw [density,if_neg h,if_pos (show ∃ v∈Ioo (0:ℝ) 1, Q (p 2) v=(x-p 0)/p 1 from ⟨u,hu,heq⟩),UnivariateML.AE10TukeyLambda.interiorCDF_eq hu heq]
      exact div_nonneg (UnivariateML.TL3HeldMu.fitted_weight_bounds hp.2 (Ioo_subset_Icc_self hu)).1 hp.1.le
    · rw [density,if_neg h,if_neg he]

theorem density_nonneg {p : V} (hp : p∈fitDomain) (x : ℝ) : 0≤density x p :=
  density_nonneg_wide (fit_wide hp) x

theorem obs_log_analytic {p : V} (hs : 0<p 1) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1)
    {x : ℝ} (he : Q (p 2) u=(x-p 0)/p 1) : AnalyticAt ℝ (fun x ↦ logDensity x p) x := by
  have h := UnivariateML.AE10TukeyLambda.interior_logDensity_analytic hs hu he
  have ha : AnalyticAt ℝ (fun x : ℝ ↦ (p 2,p 0,p 1,x)) x :=
    analyticAt_const.prod (analyticAt_const.prod (analyticAt_const.prod analyticAt_id))
  exact h.comp (f := fun x : ℝ ↦ (p 2,p 0,p 1,x)) (x := x) ha

theorem truth_log_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ logDensity x p) := by
  apply continuous_iff_continuousAt.mpr
  intro x
  obtain ⟨u,hu,he⟩ := UnivariateML.TLHeldScale.nonpositive_quantile_surjective hp.2.2.le ((x-p 0)/p 1)
  exact (obs_log_analytic hp.1 hu he).continuousAt

theorem truth_density_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ density x p) := by
  have h : (fun x ↦ density x p) = fun x ↦ exp (logDensity x p) := by
    funext x
    rw [logDensity_eq hp,exp_log (truth_density_pos hp x)]
  rw [h]
  exact Real.continuous_exp.comp (truth_log_continuous hp)

theorem density_integrable_integral {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ density x p) ∧ (∫ x,density x p)=1 := by
  have hs := hp.1
  have hcov := physical_covers hs hp.2.2.le
  have hd (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) : HasDerivWithinAt (physical p) (p 1*(u^(p 2-1)+(1-u)^(p 2-1))) (Ioo 0 1) u := (physical_deriv (p:=p) hu).hasDerivWithinAt (s:=Ioo (0:ℝ) 1)
  have hprod (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) :
      |p 1*(u^(p 2-1)+(1-u)^(p 2-1))| • density (physical p u) p=1 := by
    rw [density_on_graph (truth_fit hp) hu,UnivariateML.AE10TukeyLambda.weight_eq_jac hu]
    change |p 1*UnivariateML.AE10TukeyLambda.jac (p 2) u| • ((UnivariateML.AE10TukeyLambda.jac (p 2) u)⁻¹/p 1)=1
    rw [abs_of_pos (mul_pos hs (UnivariateML.AE10TukeyLambda.jac_pos hu)),smul_eq_mul]
    field_simp [hs.ne',(UnivariateML.AE10TukeyLambda.jac_pos (l:=p 2) hu).ne']
  have he : (fun u ↦ |p 1*(u^(p 2-1)+(1-u)^(p 2-1))| • density (physical p u) p)
      =ᵐ[volume.restrict (Ioo (0:ℝ) 1)] fun _ ↦ (1:ℝ) :=
    (ae_restrict_mem measurableSet_Ioo).mono hprod
  have hi := (integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioo hd
    (physical_inj hs) (fun x ↦ density x p))
  have hv : volume (Ioo (0:ℝ) 1)=1 := by simp
  have hconst : Integrable (fun _ : ℝ ↦ (1:ℝ)) (volume.restrict (Ioo (0:ℝ) 1)) :=
    integrable_const_iff.mpr (Or.inr (by constructor; rw [Measure.restrict_apply_univ,hv]; norm_num))
  have hI := hi.mpr (hconst.congr he.symm)
  rw [hcov,integrableOn_univ] at hI
  have hInt := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo hd
    (physical_inj hs) (fun x ↦ density x p)
  rw [hcov,Measure.restrict_univ,integral_congr_ae he,integral_const] at hInt
  simpa [Measure.real,hv] using And.intro hI hInt

noncomputable def law (p : V) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem probability {p : V} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  have h := density_integrable_integral hp
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal h.1
      (ae_of_all _ fun x ↦ (truth_density_pos hp x).le),h.2,ENNReal.ofReal_one]

theorem law_null_iff {p : V} (hp : p∈domain) (S : Set ℝ) : law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (truth_density_continuous hp).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p)≠0}=univ := by
    ext x
    simp [truth_density_pos hp x]
  rw [he,univ_inter]

theorem integrable_law_iff {p : V} (hp : p∈domain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun u ↦ f (physical p u)) (volume.restrict (Ioo (0:ℝ) 1)) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (truth_density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg (truth_fit hp) _)]
  have hd (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) :
      HasDerivWithinAt (physical p) (p 1*(u^(p 2-1)+(1-u)^(p 2-1))) (Ioo 0 1) u :=
    (physical_deriv hu).hasDerivWithinAt
  have h := integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioo hd
    (physical_inj hp.1) (fun x ↦ density x p • f x)
  rw [physical_covers hp.1 hp.2.2.le,integrableOn_univ] at h
  rw [h]
  apply integrable_congr
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [density_on_graph (truth_fit hp) hu,UnivariateML.AE10TukeyLambda.weight_eq_jac hu]
  rw [show u^(p 2-1)+(1-u)^(p 2-1)=UnivariateML.AE10TukeyLambda.jac (p 2) u from rfl]
  rw [abs_of_pos (mul_pos hp.1 (UnivariateML.AE10TukeyLambda.jac_pos hu)),smul_smul]
  have he : p 1*UnivariateML.AE10TukeyLambda.jac (p 2) u *
      ((UnivariateML.AE10TukeyLambda.jac (p 2) u)⁻¹/p 1)=1 := by
    field_simp [hp.1.ne',(UnivariateML.AE10TukeyLambda.jac_pos (l:=p 2) hu).ne']
  rw [he,one_smul]

theorem log_graph {p : V} (hp : p∈domain) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    logDensity (physical p u) p = -log (p 1)-log (u^(p 2-1)+(1-u)^(p 2-1)) := by
  rw [logDensity_eq hp,density_on_graph (truth_fit hp) hu,
    UnivariateML.AE10TukeyLambda.weight_eq_jac hu,
    log_div (inv_ne_zero (UnivariateML.AE10TukeyLambda.jac_pos hu).ne') hp.1.ne',log_inv]
  change -log (u^(p 2-1)+(1-u)^(p 2-1))-log (p 1)=_
  ring

theorem log_graph_bound {p : V} (hp : p∈domain) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    |logDensity (physical p u) p|≤ |log (p 1)|+log 2+2*(|log u|+|log (1-u)|) := by
  have hv := sub_pos.mpr hu.2
  have hvl : 1-u≤1 := by linarith [hu.1]
  let a := u^(p 2-1)
  let b := (1-u)^(p 2-1)
  have ha : 1≤a := Real.one_le_rpow_of_pos_of_le_one_of_nonpos hu.1 hu.2.le (by linarith [hp.2.2])
  have hb : 1≤b := Real.one_le_rpow_of_pos_of_le_one_of_nonpos hv hvl (by linarith [hp.2.2])
  have hab : 0<a+b := by linarith
  have hle : a+b≤2*a*b := by nlinarith [mul_nonneg (sub_nonneg.mpr ha) (sub_nonneg.mpr hb)]
  have hlog := Real.log_le_log hab hle
  rw [Real.log_mul (by positivity : (2:ℝ)*a≠0) (by linarith : b≠0),
      Real.log_mul two_ne_zero (by linarith : a≠0)] at hlog
  have he : log a=(p 2-1)*log u := by dsimp [a]; rw [Real.log_rpow hu.1]
  have hf : log b=(p 2-1)*log (1-u) := by dsimp [b]; rw [Real.log_rpow hv]
  rw [he,hf] at hlog
  have hl : log u≤0 := Real.log_nonpos hu.1.le hu.2.le
  have hl' : log (1-u)≤0 := Real.log_nonpos hv.le hvl
  rw [log_graph hp hu]
  change |-log (p 1)-log (a+b)|≤_
  refine (abs_sub _ _).trans ?_
  rw [abs_neg,abs_of_nonneg (Real.log_nonneg (by linarith : 1≤a+b)),abs_of_nonpos hl,abs_of_nonpos hl']
  nlinarith only [hlog, mul_nonneg (show 0≤p 2+1 by linarith [hp.2.1]) (neg_nonneg.mpr hl),
    mul_nonneg (show 0≤p 2+1 by linarith [hp.2.1]) (neg_nonneg.mpr hl')]

theorem truth_log_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  rw [integrable_law_iff hp]
  have h1 : IntegrableOn (fun u : ℝ ↦ log u) (Ioo 0 1) := by
    exact (intervalIntegral.intervalIntegrable_log' (a:=0) (b:=1)).1.mono_set Ioo_subset_Ioc_self
  have h2 : IntegrableOn (fun u : ℝ ↦ log (1-u)) (Ioo 0 1) := by
    have h : IntervalIntegrable (fun u : ℝ ↦ log (1-u)) volume 0 1 := by
      simpa [sub_eq_add_neg,add_comm] using (intervalIntegral.intervalIntegrable_log' (a:=1) (b:=0)).comp_sub_left 1
    exact h.1.mono_set Ioo_subset_Ioc_self
  have hv : volume (Ioo (0:ℝ) 1)=1 := by simp
  letI : IsFiniteMeasure (volume.restrict (Ioo (0:ℝ) 1)) := ⟨by rw [Measure.restrict_apply_univ,hv]; norm_num⟩
  apply ((integrable_const (|log (p 1)|+log 2)).add ((h1.abs.add h2.abs).const_mul 2)).mono'
  · apply AEMeasurable.aestronglyMeasurable
    apply (truth_log_continuous hp).measurable.comp_aemeasurable
    apply ContinuousOn.aemeasurable (s:=Ioo (0:ℝ) 1) _ measurableSet_Ioo
    exact fun u hu ↦ (physical_deriv (p:=p) hu).continuousAt.continuousWithinAt
  · filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact log_graph_bound hp hu

theorem logE_eq {p : V} (hp : p∈domain) (x : ℝ) : logE x p=(logDensity x p : EReal) := by
  rw [logE,if_neg (truth_density_pos hp x).ne',logDensity_eq hp]

theorem logE_upper {p : V} (hp : p∈fitDomain) (x : ℝ) :
    logE x p ≤ ((log 513-log (p 1)-log (1+((x-p 0)/p 1)^2) : ℝ) : EReal) := by
  by_cases h : density x p=0
  · simp [logE,h]
  · have hpos := lt_of_le_of_ne (density_nonneg hp x) (Ne.symm h)
    have hlog := Real.log_le_log hpos (density_radial hp x)
    rw [Real.log_div (by norm_num : (513:ℝ)≠0) (by positivity [hp.1]),
      Real.log_mul hp.1.ne' (by positivity : 1+((x-p 0)/p 1)^2≠0)] at hlog
    rw [logE,if_neg h,EReal.coe_le_coe_iff]
    linarith

end Asymptotics.TukeyLambdaRegular
