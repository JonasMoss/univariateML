module

public import Asymptotics.Families.TukeyLambdaBase
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false

/-! # Compact Tukey-lambda chart below the uniform face -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory Classical
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.TLHeldScale (Q)
open UnivariateML.LocScaleTukeyLambda (weight)

def compactDomain : Set V := {q∈wideDomain | q 2≤1/2}

/-- Compactable parameter domain capped strictly below the uniform alias. -/
def boundedCap (c : ℝ) : Set V := {q∈wideDomain | q 2≤c}


theorem physical_strictMono {p : V} (hs : 0<p 1) : StrictMonoOn (physical p) (Ioo 0 1) := by
  intro u hu v hv h
  exact add_lt_add_right (mul_lt_mul_of_pos_left
    (UnivariateML.AE10TukeyLambda.quantile_strictMono (p 2) hu hv h) hs) _

theorem physical_image_positive {p : V} (hs : 0<p 1) (hl : 0<p 2) :
    physical p '' Ioo 0 1=Ioo (p 0-p 1/p 2) (p 0+p 1/p 2) := by
  ext x
  constructor
  · rintro ⟨u,hu,rfl⟩
    have h := UnivariateML.LocScaleTukeyLambda.quantile_interior_bounds hl hu
    have he : Q (p 2) u=UnivariateML.LocScaleTukeyLambda.quantile (p 2) u := by simp [Q,hl.ne']
    rw [← he] at h
    unfold physical
    constructor
    · have hh := mul_lt_mul_of_pos_left h.1 hs
      have he' : p 1*(-1/p 2) = -(p 1/p 2) := by ring
      rw [he'] at hh
      linarith
    · have hh := mul_lt_mul_of_pos_left h.2 hs
      have he' : p 1*(1/p 2) = p 1/p 2 := by ring
      rw [he'] at hh
      linarith
  · intro hx
    have h : (x-p 0)/p 1∈Icc (-1/p 2) (1/p 2) := by
      constructor
      · apply (le_div_iff₀ hs).mpr
        have hh : -1/p 2*p 1=-(p 1/p 2) := by ring
        rw [hh]
        linarith [hx.1]
      · apply (div_le_iff₀ hs).mpr
        have hh : 1/p 2*p 1=p 1/p 2 := by ring
        rw [hh]
        linarith [hx.2]
    obtain ⟨u,hu,he⟩ := UnivariateML.LocScaleTukeyLambda.quantile_covers hl h
    have huint : u∈Ioo (0:ℝ) 1 := by
      constructor
      · apply hu.1.lt_of_ne
        intro he0
        rw [← he0,UnivariateML.LocScaleTukeyLambda.quantile_zero hl] at he
        have hh := (eq_div_iff hs.ne').mp he
        rw [show -1/p 2*p 1=-(p 1/p 2) by ring] at hh
        linarith [hx.1]
      · apply hu.2.lt_of_ne
        intro he1
        rw [he1,UnivariateML.LocScaleTukeyLambda.quantile_one hl] at he
        have hh := (eq_div_iff hs.ne').mp he
        rw [show 1/p 2*p 1=p 1/p 2 by ring] at hh
        linarith [hx.2]
    refine ⟨u,huint,?_⟩
    unfold physical
    rw [show Q (p 2) u=UnivariateML.LocScaleTukeyLambda.quantile (p 2) u by simp [Q,hl.ne'],he]
    field_simp [hs.ne']
    ring

theorem physical_image_measurable {p : V} (hs : 0<p 1) : MeasurableSet (physical p '' Ioo 0 1) := by
  by_cases h : 0<p 2
  · rw [physical_image_positive hs h]; exact measurableSet_Ioo
  · rw [physical_covers hs (le_of_not_gt h)]; exact MeasurableSet.univ

theorem boundedCap_density_off_image {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {x : ℝ}
    (hx : x∉physical p '' Ioo 0 1) : density x p=0 := by
  have h1 : p 2≠1 := by linarith [hp.2]
  have hn : ¬∃ u∈Ioo (0:ℝ) 1, Q (p 2) u=(x-p 0)/p 1 := by
    rintro ⟨u,hu,he⟩
    apply hx
    refine ⟨u,hu,?_⟩
    unfold physical
    rw [he]
    field_simp [hp.1.1.ne']
    ring
  rw [density,if_neg h1,if_neg hn]

theorem density_mul_jac {p : V} (hp : p∈wideDomain) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    (p 1*(u^(p 2-1)+(1-u)^(p 2-1)))*density (physical p u) p=1 := by
  rw [density_on_graph_wide hp hu,UnivariateML.AE10TukeyLambda.weight_eq_jac hu]
  change p 1*UnivariateML.AE10TukeyLambda.jac (p 2) u *
    ((UnivariateML.AE10TukeyLambda.jac (p 2) u)⁻¹/p 1)=1
  field_simp [hp.1.ne',(UnivariateML.AE10TukeyLambda.jac_pos (l:=p 2) hu).ne']

theorem boundedCap_density_integrable {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) :
    Integrable (fun x ↦ density x p) ∧ (∫ x,density x p)=1 := by
  let A := physical p '' Ioo 0 1
  have hA : MeasurableSet A := physical_image_measurable hp.1.1
  have hd (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) :
      HasDerivWithinAt (physical p) (p 1*(u^(p 2-1)+(1-u)^(p 2-1))) (Ioo 0 1) u :=
    (physical_deriv hu).hasDerivWithinAt
  have he : (fun u ↦ |p 1*(u^(p 2-1)+(1-u)^(p 2-1))| • density (physical p u) p)
      =ᵐ[volume.restrict (Ioo (0:ℝ) 1)] fun _ ↦ (1:ℝ) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    rw [abs_of_pos (by positivity [hp.1.1,hu.1,sub_pos.mpr hu.2]),smul_eq_mul]
    exact density_mul_jac hp.1 hu
  have hvol : volume (Ioo (0:ℝ) 1)=1 := by simp
  letI : IsFiniteMeasure (volume.restrict (Ioo (0:ℝ) 1)) := ⟨by rw [Measure.restrict_apply_univ,hvol]; norm_num⟩
  have hi : IntegrableOn (fun x ↦ density x p) A :=
    (integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioo hd
      (physical_inj hp.1.1) (fun x ↦ density x p)).mpr ((integrable_const 1).congr he.symm)
  have hInt := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo hd
    (physical_inj hp.1.1) (fun x ↦ density x p)
  rw [integral_congr_ae he,integral_const] at hInt
  have hEq : A.indicator (fun x ↦ density x p)=fun x ↦ density x p := by
    funext x
    by_cases hx : x∈A
    · exact indicator_of_mem hx _
    · rw [indicator_of_notMem hx,boundedCap_density_off_image hc hp hx]
  rw [← hEq]
  refine ⟨(integrable_indicator_iff hA).mpr hi,?_⟩
  rw [integral_indicator hA]
  simpa [A,Measure.real,hvol] using hInt

theorem density_compact_integrable {p : V} (hp : p∈compactDomain) :
    Integrable (fun x ↦ density x p) ∧ (∫ x,density x p)=1 :=
  boundedCap_density_integrable (by norm_num) hp

theorem boundedCap_quantile_integral {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    (∫ x in Iio (physical p u), density x p)=u := by
  let A := physical p '' Ioo 0 1
  have hA : MeasurableSet A := physical_image_measurable hp.1.1
  have hset : physical p '' Ioo 0 u = A ∩ Iio (physical p u) := by
    ext x
    constructor
    · rintro ⟨v,hv,rfl⟩
      have hv' : v∈Ioo 0 1 := ⟨hv.1,hv.2.trans hu.2⟩
      exact ⟨⟨v,hv',rfl⟩,physical_strictMono hp.1.1 hv' hu hv.2⟩
    · rintro ⟨⟨v,hv,rfl⟩,hx⟩
      have hvu : v<u := by
        by_contra! hh
        exact (not_lt_of_ge ((physical_strictMono hp.1.1).monotoneOn hu hv hh)) hx
      exact ⟨v,⟨hv.1,hvu⟩,rfl⟩
  have hd (v : ℝ) (hv : v∈Ioo 0 u) :
      HasDerivWithinAt (physical p) (p 1*(v^(p 2-1)+(1-v)^(p 2-1))) (Ioo 0 u) v :=
    (physical_deriv ⟨hv.1,hv.2.trans hu.2⟩).hasDerivWithinAt
  have hi := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo hd
    ((physical_inj hp.1.1).mono (Ioo_subset_Ioo le_rfl hu.2.le)) (fun x ↦ density x p)
  have he : (fun v ↦ |p 1*(v^(p 2-1)+(1-v)^(p 2-1))| • density (physical p v) p)
      =ᵐ[volume.restrict (Ioo 0 u)] fun _ ↦ (1:ℝ) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with v hv
    have hv' : v∈Ioo 0 1 := ⟨hv.1,hv.2.trans hu.2⟩
    rw [abs_of_pos (by positivity [hp.1.1,hv'.1,sub_pos.mpr hv'.2]),smul_eq_mul]
    exact density_mul_jac hp.1 hv'
  rw [hset,integral_congr_ae he,integral_const] at hi
  have heq : A.indicator (fun x ↦ density x p)=fun x ↦ density x p := by
    funext x
    by_cases hx : x∈A
    · exact indicator_of_mem hx _
    · rw [indicator_of_notMem hx,boundedCap_density_off_image hc hp hx]
  rw [← heq,integral_indicator hA,Measure.restrict_restrict hA]
  simpa [Measure.real,Real.volume_Ioo,hu.1.le] using hi


theorem quantile_integral {p : V} (hp : p∈compactDomain) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    (∫ x in Iio (physical p u), density x p)=u :=
  boundedCap_quantile_integral (by norm_num) hp hu

theorem truth_quantile_unique {p q : V} (hp : p∈domain) (hq : q∈compactDomain)
    (h : (fun x ↦ density x p)=ᵐ[volume] fun x ↦ density x q)
    {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) : physical p u=physical q u := by
  have hpc : p∈compactDomain := ⟨fit_wide (truth_fit hp),hp.2.2.le.trans (by norm_num)⟩
  have h1 := quantile_integral hpc hu
  have h2 := quantile_integral hq hu
  have h2' : (∫ x in Iio (physical q u),density x p)=u :=
    (integral_congr_ae (ae_restrict_of_ae h)).trans h2
  -- The true distribution has strictly increasing CDF.
  have strict (a b : ℝ) (hab : a<b) :
      (∫ x in Iio a,density x p)<∫ x in Iio b,density x p := by
    obtain ⟨s,hs,he⟩ : a∈physical p '' Ioo 0 1 := by rw [physical_covers hp.1 hp.2.2.le]; trivial
    obtain ⟨t,ht,he'⟩ : b∈physical p '' Ioo 0 1 := by rw [physical_covers hp.1 hp.2.2.le]; trivial
    rw [← he,← he',quantile_integral hpc hs,quantile_integral hpc ht]
    by_contra! hh
    exact hab.not_ge (by rw [← he,← he']; exact (physical_strictMono hp.1).monotoneOn ht hs hh)
  rcases lt_trichotomy (physical p u) (physical q u) with hh|hh|hh
  · have hlt := strict _ _ hh
    linarith
  · exact hh
  · have hlt := strict _ _ hh
    linarith

theorem quantile_identifiable {p q : V} (hp : p∈domain) (hq : q∈compactDomain)
    (h : (fun x ↦ density x p)=ᵐ[volume] fun x ↦ density x q) : p=q := by
  have he (u : ℝ) (hu : u∈Ioo 0 1) : physical p u=physical q u :=
    truth_quantile_unique hp hq h hu
  have hc : (1/2:ℝ)∈Ioo 0 1 := by norm_num
  have h0 : p 0=q 0 := by
    have hh := he (1/2) hc
    have hc' (l : ℝ) : Q l (1/2)=0 := by
      unfold Q UnivariateML.LocScaleTukeyLambda.quantile
      rw [show (1:ℝ)-1/2=1/2 by ring]
      simp
    simpa only [physical,hc',mul_zero,add_zero] using hh
  let D (r : V) (u : ℝ) := r 1*(u^(r 2-1)+(1-u)^(r 2-1))
  let E (r : V) (u : ℝ) := r 1*(r 2-1)*(u^(r 2-2)-(1-u)^(r 2-2))
  let F (r : V) (u : ℝ) := r 1*(r 2-1)*(r 2-2)*(u^(r 2-3)+(1-u)^(r 2-3))
  have hD (u : ℝ) (hu : u∈Ioo 0 1) : D p u=D q u := by
    have hv : physical p =ᶠ[𝓝 u] physical q := by
      filter_upwards [Ioo_mem_nhds hu.1 hu.2] with v hv
      exact he v hv
    exact ((physical_deriv (p:=p) hu).congr_of_eventuallyEq hv.symm).unique (physical_deriv (p:=q) hu)
  have hd (r : V) (u : ℝ) (hu : u∈Ioo 0 1) : HasDerivAt (D r) (E r u) u := by
    have h1 := hasDerivAt_rpow_const (p:=r 2-1) (x:=u) (Or.inl hu.1.ne')
    have h2 := (hasDerivAt_rpow_const (p:=r 2-1) (x:=1-u)
      (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
    have h := (h1.add h2).const_mul (r 1)
    convert h using 1 <;> first | rfl | (dsimp [E]; ring_nf)
  have hE (u : ℝ) (hu : u∈Ioo 0 1) : E p u=E q u := by
    have hv : D p =ᶠ[𝓝 u] D q := by
      filter_upwards [Ioo_mem_nhds hu.1 hu.2] with v hv
      exact hD v hv
    exact ((hd p u hu).congr_of_eventuallyEq hv.symm).unique (hd q u hu)
  have hd' (r : V) (u : ℝ) (hu : u∈Ioo 0 1) : HasDerivAt (E r) (F r u) u := by
    have h1 := hasDerivAt_rpow_const (p:=r 2-2) (x:=u) (Or.inl hu.1.ne')
    have h2 := (hasDerivAt_rpow_const (p:=r 2-2) (x:=1-u)
      (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
    have h := (h1.sub h2).const_mul (r 1*(r 2-1))
    convert h using 1 <;> first | rfl | (dsimp [F]; ring_nf)
  have hF : F p (1/2)=F q (1/2) := by
    have hv : E p =ᶠ[𝓝 (1/2:ℝ)] E q := by
      filter_upwards [Ioo_mem_nhds hc.1 hc.2] with v hv
      exact hE v hv
    exact ((hd' p _ hc).congr_of_eventuallyEq hv.symm).unique (hd' q _ hc)
  have hD0 := hD (1/2) hc
  have hrel (r : V) : F r (1/2)=4*(r 2-1)*(r 2-2)*D r (1/2) := by
    dsimp [D,F]
    rw [show (1:ℝ)-1/2=1/2 by ring]
    have he : (1/2:ℝ)^(r 2-3)=(1/2:ℝ)^(r 2-1)*4 := by
      rw [show r 2-3=r 2-1+(-2:ℝ) by ring,rpow_add (by norm_num : (0:ℝ)<1/2)]
      norm_num [rpow_neg (by norm_num : (0:ℝ)≤1/2),rpow_two]
    rw [he]
    ring
  rw [hrel,hrel,← hD0] at hF
  have hdp : D p (1/2)≠0 := by dsimp [D]; positivity [hp.1]
  have hh := mul_right_cancel₀ hdp hF
  have hprod : (p 2-q 2)*(p 2+q 2-3)=0 := by nlinarith only [hh]
  have h2 : p 2=q 2 := by
    rcases mul_eq_zero.mp hprod with h|h
    · linarith
    · exfalso; linarith [hp.2.2,hq.2]
  have h1 : p 1=q 1 := by
    dsimp [D] at hD0
    rw [h2] at hD0
    exact mul_right_cancel₀ (by positivity : (1/2:ℝ)^(q 2-1)+(1-1/2)^(q 2-1)≠0) hD0
  ext i
  fin_cases i <;> assumption

theorem boundedCap_density_on_observation {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {x u : ℝ}
    (hu : u∈Ioo (0:ℝ) 1) (he : Q (p 2) u=(x-p 0)/p 1) :
    density x p=weight (p 2) u/p 1 := by
  have h1 : p 2≠1 := by linarith [hp.2]
  rw [density,if_neg h1,if_pos (show ∃ v∈Ioo (0:ℝ) 1,Q (p 2) v=(x-p 0)/p 1 from ⟨u,hu,he⟩),
    UnivariateML.AE10TukeyLambda.interiorCDF_eq hu he]

theorem density_on_observation {p : V} (hp : p∈compactDomain) {x u : ℝ}
    (hu : u∈Ioo (0:ℝ) 1) (he : Q (p 2) u=(x-p 0)/p 1) :
    density x p=weight (p 2) u/p 1 :=
  boundedCap_density_on_observation (by norm_num) hp hu he

theorem boundedCap_density_graph_exp {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {x u : ℝ}
    (hu : u∈Ioo (0:ℝ) 1) (he : Q (p 2) u=(x-p 0)/p 1) :
    density x p=exp (logDensity x p) := by
  rw [boundedCap_density_on_observation hc hp hu he,logDensity,UnivariateML.AE10TukeyLambda.interior_logDensity_eq hp.1.1 hu he]
  rw [exp_log]
  rw [UnivariateML.AE10TukeyLambda.weight_eq_jac hu]
  exact div_pos (inv_pos.mpr (UnivariateML.AE10TukeyLambda.jac_pos hu)) hp.1.1

theorem boundedCap_weight_small {c l u : ℝ} (hc : c<1) (hl : l≤c) (hu : u∈Ioo (0:ℝ) 1) :
    weight l u≤u^(1-c) ∧ weight l u≤(1-u)^(1-c) := by
  have h₁ : l<1 := by linarith
  rw [weight,if_pos h₁]
  let a := u^(1-l)
  let b := (1-u)^(1-l)
  have ha : 0<a := rpow_pos_of_pos hu.1 _
  have hb : 0<b := rpow_pos_of_pos (sub_pos.mpr hu.2) _
  have h₁ : a*b/(a+b)≤a := (div_le_iff₀ (add_pos ha hb)).mpr (by nlinarith [sq_nonneg a])
  have h₂ : a*b/(a+b)≤b := (div_le_iff₀ (add_pos ha hb)).mpr (by nlinarith [sq_nonneg b])
  exact ⟨h₁.trans (rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (by linarith)),
    h₂.trans (rpow_le_rpow_of_exponent_ge (sub_pos.mpr hu.2) (by linarith [hu.1]) (by linarith))⟩

theorem physical_continuous (u : ℝ) (hu : u∈Ioo 0 1) :
    Continuous (fun p : V ↦ physical p u) := by
  have hQ : Continuous (fun l : ℝ ↦ Q l u) := by
    apply continuous_iff_continuousAt.mpr
    intro l
    have h := UnivariateML.AE4TukeyLambda.quantileExtended_analytic l u hu
    exact (h.comp (f := fun l : ℝ ↦ (l,u)) (x := l) (analyticAt_id.prod analyticAt_const)).continuousAt
  exact (PiLp.continuous_apply 2 _ 0).add ((PiLp.continuous_apply 2 _ 1).mul
    (hQ.comp (PiLp.continuous_apply 2 _ 2)))

theorem boundedCap_density_joint {c : ℝ} (hc : c<1) : ContinuousOn (fun z : ℝ×V ↦ density z.1 z.2)
    (univ ×ˢ boundedCap c) := by
  intro z hz
  let p := z.2
  let x := z.1
  have hp : p∈boundedCap c := hz.2
  by_cases hg : ∃ u∈Ioo (0:ℝ) 1,Q (p 2) u=(x-p 0)/p 1
  · obtain ⟨u,hu,he⟩ := hg
    have h := UnivariateML.AE10TukeyLambda.interior_logDensity_analytic hp.1.1 hu he
    have hj (i : Fin 3) : AnalyticAt ℝ (fun w : ℝ×V ↦ w.2 i) z :=
      ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).analyticAt _).comp analyticAt_snd
    have hmap : AnalyticAt ℝ (fun w : ℝ×V ↦ (w.2 2,w.2 0,w.2 1,w.1)) z :=
      (hj 2).prod ((hj 0).prod ((hj 1).prod analyticAt_fst))
    have hcont : ContinuousAt (fun w : ℝ×V ↦ exp (logDensity w.1 w.2)) z :=
      Real.continuous_exp.continuousAt.comp (h.comp (f:=fun w : ℝ×V ↦ (w.2 2,w.2 0,w.2 1,w.1)) hmap).continuousAt
    have hnear := UnivariateML.AE10TukeyLambda.close_inversion hu he
    have hnum : Continuous (fun w : ℝ×V ↦ w.1-w.2 0) :=
      continuous_fst.sub ((PiLp.continuous_apply 2 _ 0).comp continuous_snd)
    have hden : Continuous (fun w : ℝ×V ↦ w.2 1) :=
      (PiLp.continuous_apply 2 _ 1).comp continuous_snd
    have hshape : Continuous (fun w : ℝ×V ↦ w.2 2) :=
      (PiLp.continuous_apply 2 _ 2).comp continuous_snd
    have hm : ContinuousAt (fun w : ℝ×V ↦ (w.2 2,(w.1-w.2 0)/w.2 1)) z :=
      hshape.continuousAt.prodMk (hnum.continuousAt.div hden.continuousAt hp.1.1.ne')
    have hev := hm.tendsto.eventually hnear
    apply hcont.continuousWithinAt.congr_of_eventuallyEq
    · filter_upwards [hev.filter_mono nhdsWithin_le_nhds,self_mem_nhdsWithin] with w hw hwD
      exact boundedCap_density_graph_exp hc hwD.2 hw.1 hw.2
    · exact boundedCap_density_graph_exp hc hp hu he
  · have hpos : 0<p 2 := by
      by_contra! h
      exact hg (UnivariateML.TLHeldScale.nonpositive_quantile_surjective h _)
    have hm : x∉physical p '' Ioo 0 1 := by
      rintro ⟨u,hu,he⟩
      apply hg
      refine ⟨u,hu,?_⟩
      rw [← he,physical,add_sub_cancel_left,mul_div_cancel_left₀ _ hp.1.1.ne']
    have hz0 : density x p=0 := boundedCap_density_off_image hc hp hm
    rw [Metric.continuousWithinAt_iff]
    intro ε hε
    let d := min (1/4:ℝ) ((ε*p 1/4)^(1/(1-c)))
    have hd : 0<d := lt_min (by norm_num) (rpow_pos_of_pos (by positivity [hp.1.1]) _)
    have hd1 : d<1 := (min_le_left _ _).trans_lt (by norm_num)
    have hδ : 0<ε*p 1/4 := by positivity [hp.1.1]
    have hd' : d^(1-c)≤ε*p 1/4 := by
      calc
        _ ≤ ((ε*p 1/4)^(1/(1-c)))^(1-c) :=
          rpow_le_rpow hd.le (min_le_right _ _) (sub_nonneg.mpr hc.le)
        _ = _ := by rw [←rpow_mul hδ.le]; rw [one_div_mul_cancel (sub_ne_zero.mpr hc.ne'),rpow_one]
    have hlr : x≤p 0-p 1/p 2 ∨ p 0+p 1/p 2≤x := by
      rw [physical_image_positive hp.1.1 hpos] at hm
      exact (not_and_or.mp hm).imp le_of_not_gt le_of_not_gt
    let u := if x≤p 0-p 1/p 2 then d else 1-d
    have hu : u∈Ioo 0 1 := by
      by_cases h : x≤p 0-p 1/p 2
      · simpa [u,h] using (show d∈Ioo 0 1 from ⟨hd,hd1⟩)
      · simp [u,h,hd,hd1]
    have hphys : Continuous (fun w : ℝ×V ↦ physical w.2 u) := (physical_continuous u hu).comp continuous_snd
    have hs := ((PiLp.continuous_apply 2 _ 1).comp continuous_snd).continuousAt (x:=z)
      (Ioi_mem_nhds (show p 1/2<p 1 by linarith [hp.1.1]))
    have hnear : ∀ᶠ w : ℝ×V in 𝓝 z,
        p 1/2<w.2 1 ∧ (if x≤p 0-p 1/p 2 then w.1<physical w.2 u else physical w.2 u<w.1) := by
      by_cases hleft : x≤p 0-p 1/p 2
      · have hq : x<physical p u := hleft.trans_lt (by
          have hh : physical p u∈physical p '' Ioo 0 1 := mem_image_of_mem _ hu
          rw [physical_image_positive hp.1.1 hpos] at hh
          exact hh.1)
        have hev := (continuous_fst.continuousAt (x:=z)).eventually_lt hphys.continuousAt hq
        filter_upwards [hs,hev] with w hw hw'
        exact ⟨hw,by simpa [hleft] using hw'⟩
      · have hq : physical p u<x := (show physical p u<p 0+p 1/p 2 from by
          have hh : physical p u∈physical p '' Ioo 0 1 := mem_image_of_mem _ hu
          rw [physical_image_positive hp.1.1 hpos] at hh
          exact hh.2).trans_le (hlr.resolve_left hleft)
        have hev := hphys.continuousAt.eventually_lt continuous_fst.continuousAt hq
        filter_upwards [hs,hev] with w hw hw'
        exact ⟨hw,by simpa [hleft] using hw'⟩
    have hgood : ∀ᶠ w : ℝ×V in 𝓝 z, w∈univ ×ˢ boundedCap c →
        dist (density w.1 w.2) (density x p)<ε := by
      filter_upwards [hnear] with w hw hwD
      rw [hz0,dist_zero_right,Real.norm_of_nonneg (density_nonneg_wide hwD.2.1 _)]
      by_cases hG : ∃ v∈Ioo (0:ℝ) 1,Q (w.2 2) v=(w.1-w.2 0)/w.2 1
      · obtain ⟨v,hv,he⟩ := hG
        have hvx : physical w.2 v=w.1 := by
          unfold physical; rw [he]; field_simp [hwD.2.1.1.ne']; ring
        have hb : weight (w.2 2) v≤d^(1-c) := by
          by_cases hleft : x≤p 0-p 1/p 2
          · have hlt : physical w.2 v<physical w.2 d := by
              rw [hvx]; simpa [hleft,u] using hw.2
            have hvd : v≤d := by
              by_contra! hh
              exact hlt.not_ge ((physical_strictMono hwD.2.1.1).monotoneOn ⟨hd,hd1⟩ hv hh.le)
            exact (boundedCap_weight_small hc hwD.2.2 hv).1.trans
              (rpow_le_rpow hv.1.le hvd (sub_nonneg.mpr hc.le))
          · have hlt : physical w.2 (1-d)<physical w.2 v := by
              rw [hvx]; simpa [hleft,u] using hw.2
            have hvd : 1-v≤d := by
              by_contra! hh
              have hvd' : v≤1-d := by linarith
              exact hlt.not_ge ((physical_strictMono hwD.2.1.1).monotoneOn hv ⟨by linarith,by linarith⟩ hvd')
            exact (boundedCap_weight_small hc hwD.2.2 hv).2.trans
              (rpow_le_rpow (sub_nonneg.mpr hv.2.le) hvd (sub_nonneg.mpr hc.le))
        rw [boundedCap_density_on_observation hc hwD.2 hv he]
        apply (div_lt_iff₀ hwD.2.1.1).mpr
        exact (hb.trans hd').trans_lt (by nlinarith [hw.1,hε,hp.1.1])
      · have h1 : w.2 2≠1 := by linarith [hwD.2.2]
        rw [density,if_neg h1,if_neg hG]
        exact hε
    obtain ⟨r,hr,hh⟩ := Metric.mem_nhds_iff.mp hgood
    exact ⟨r,hr,fun w hw hd ↦ hh hd hw⟩

theorem density_joint : ContinuousOn (fun z : ℝ×V ↦ density z.1 z.2)
    (univ ×ˢ compactDomain) :=
  boundedCap_density_joint (by norm_num)

end Asymptotics.TukeyLambdaRegular
