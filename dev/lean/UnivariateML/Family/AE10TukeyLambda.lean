module

public import UnivariateML.Family.AE4TukeyLambda
public import UnivariateML.Family.AE1TukeyLambda
public import UnivariateML.Family.TLHeldScale
public import UnivariateML.Generic.AE5Weighted
public import UnivariateML.Generic.AE6Counts

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tukey lambda interior inversion and uniform fits

## Deviations

The fixed-shape-and-scale uniqueness result covers all strict charts and
the whole positive attaining graph below shape one. Comparisons with
positive-density nonuniform contacts are covered by
`AE17TukeyHeldShape.held_shape_scale_ae_unique`. The specified exact exceptions
remain open. In the free-shape regimes, the results identify the uniform
part of the fit and the regularity of the interior chart.
-/

@[expose] public section

namespace UnivariateML.AE10TukeyLambda

open Set Filter Real ContinuousLinearMap MeasureTheory
open scoped Topology
open AE4TukeyLambda

private theorem quantile_deriv {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (quantileExtended l) (p^(l-1) + (1-p)^(l-1)) p := by
  by_cases h : l = 0
  · subst l
    have h₁ := (hasDerivAt_id p).log hp.1.ne'
    have h₂ := ((hasDerivAt_id p).const_sub 1).log (sub_pos.mpr hp.2).ne'
    convert h₁.sub h₂ using 1
    · funext y; simp [quantileExtended]
    · simp [rpow_neg_one]; ring
  · have h₁ := hasDerivAt_rpow_const (x := p) (p := l) (Or.inl hp.1.ne')
    have h₂ := (hasDerivAt_rpow_const (x := 1-p) (p := l)
      (Or.inl (sub_pos.mpr hp.2).ne')).comp p ((hasDerivAt_id p).const_sub 1)
    convert (h₁.sub h₂).div_const l using 1
    · funext y; simp [quantileExtended, h, LocScaleTukeyLambda.quantile]
    · field_simp [h]
      ring

/-- The standardized quantile admits a jointly analytic local inverse in
(shape, observation) at every interior probability, including shape zero. -/
theorem exists_analytic_joint_inverse (l p : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∃ G : ℝ × ℝ → ℝ, AnalyticAt ℝ G (l, quantileExtended l p) ∧
      G (l, quantileExtended l p) = p ∧
      ∀ᶠ z in 𝓝 (l, quantileExtended l p),
        G z ∈ Ioo (0 : ℝ) 1 ∧ quantileExtended z.1 (G z) = z.2 := by
  let a : ℝ × ℝ := (l,p)
  let Q : ℝ × ℝ → ℝ := fun z ↦ quantileExtended z.1 z.2
  let F : ℝ × ℝ → ℝ × ℝ := fun z ↦ (z.1, Q z)
  have hQ : AnalyticAt ℝ Q a := quantileExtended_analytic l p hp
  have hF : AnalyticAt ℝ F a := analyticAt_fst.prod hQ
  let A := (fst ℝ ℝ ℝ).prod (fderiv ℝ Q a)
  have hFA : HasStrictFDerivAt F A a := (fst ℝ ℝ ℝ).hasStrictFDerivAt.prodMk
    hQ.hasStrictFDerivAt
  let c := p^(l-1) + (1-p)^(l-1)
  have hcp : 0 < c :=
    add_pos (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)
  have hcol : fderiv ℝ Q a (0, 1) = c := by
    have hpath : HasDerivAt (fun u : ℝ ↦ (l,u)) (0,1) p :=
      (hasDerivAt_const p l).prodMk (hasDerivAt_id p)
    exact (hQ.differentiableAt.hasFDerivAt.comp_hasDerivAt p hpath).unique
      (quantile_deriv hp)
  let b := fderiv ℝ Q a (1, 0)
  have formula (z : ℝ × ℝ) : A z = (z.1, z.1*b + z.2*c) := by
    have hz : z = z.1 • ((1,0) : ℝ × ℝ) + z.2 • ((0,1) : ℝ × ℝ) := by
      ext <;> simp
    change (z.1, fderiv ℝ Q a z) = _
    congr 1
    calc
      _ = fderiv ℝ Q a (z.1 • ((1,0) : ℝ × ℝ) + z.2 • ((0,1) : ℝ × ℝ)) :=
        congrArg (fderiv ℝ Q a) hz
      _ = _ := by rw [map_add,map_smul,map_smul,hcol]; rfl
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot.mpr
    intro x y h
    change A x = A y at h
    rw [formula, formula] at h
    have h₁ := congrArg Prod.fst h
    have h₂ := congrArg Prod.snd h
    change x.1 = y.1 at h₁
    change x.1*b + x.2*c = y.1*b + y.2*c at h₂
    rw [h₁] at h₂
    exact Prod.ext h₁ (mul_right_cancel₀ hcp.ne' (add_left_cancel h₂))
  have hsurj : A.range = ⊤ := by
    apply LinearMap.range_eq_top.mpr
    intro z
    refine ⟨(z.1, (z.2 - z.1*b)/c), ?_⟩
    rw [show (A.toLinearMap (z.1, (z.2 - z.1*b)/c)) =
      A (z.1, (z.2 - z.1*b)/c) from rfl, formula]
    simp [hcp.ne']
  let e := ContinuousLinearEquiv.ofBijective A hinj hsurj
  have he : HasStrictFDerivAt F (e : _ →L[ℝ] _) a := by
    simpa only [e, ContinuousLinearEquiv.coe_ofBijective] using hFA
  let R := he.toOpenPartialHomeomorph F
  have ha : a ∈ R.source := he.mem_toOpenPartialHomeomorph_source
  have hR : AnalyticAt ℝ R.symm (F a) :=
    R.analyticAt_symm' ha hF he.hasFDerivAt.fderiv
  have hsym : R.symm (F a) = a := R.left_inv ha
  refine ⟨fun z ↦ (R.symm z).2, analyticAt_snd.comp hR, congrArg Prod.snd hsym, ?_⟩
  have hr : F a ∈ R.target := R.mapsTo ha
  have hinside : ∀ᶠ z in 𝓝 (F a), (R.symm z).2 ∈ Ioo (0 : ℝ) 1 :=
    (analyticAt_snd.comp hR).continuousAt (by
      change Ioo 0 1 ∈ 𝓝 (R.symm (F a)).2
      rw [hsym]
      exact Ioo_mem_nhds hp.1 hp.2)
  filter_upwards [R.open_target.mem_nhds hr, hinside] with z hz hi
  have hEq : F (R.symm z) = z := R.right_inv hz
  have hf := congrArg (Prod.fst : ℝ × ℝ → ℝ) hEq
  have hg := congrArg (Prod.snd : ℝ × ℝ → ℝ) hEq
  have h₁ : (R.symm z).1 = z.1 := hf
  have h₂ : quantileExtended (R.symm z).1 (R.symm z).2 = z.2 := hg
  exact ⟨hi, h₁ ▸ h₂⟩

private theorem quantile_strictMono (l : ℝ) :
    StrictMonoOn (quantileExtended l) (Ioo 0 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Ioo 0 1)
  · intro t ht
    exact (quantile_deriv ht).continuousAt.continuousWithinAt
  · intro t ht
    have hp : t ∈ Ioo (0 : ℝ) 1 := interior_subset ht
    rw [(quantile_deriv hp).deriv]
    exact add_pos (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)

/-- The probability associated with an interior observation, with a default
value off the interior image. -/
noncomputable def interiorCDF (z : ℝ × ℝ) : ℝ := by
  classical
  exact if h : ∃ p ∈ Ioo 0 1, quantileExtended z.1 p = z.2 then h.choose else 0

private theorem interiorCDF_eq {l u p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1)
    (hu : quantileExtended l p = u) : interiorCDF (l,u) = p := by
  have h : ∃ q ∈ Ioo (0 : ℝ) 1, quantileExtended l q = u := ⟨p,hp,hu⟩
  rw [interiorCDF, dite_eq_left h]
  exact (quantile_strictMono l).injOn h.choose_spec.1 hp (h.choose_spec.2.trans hu.symm)

private theorem analytic_CDF {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ interiorCDF (l, quantileExtended l p) := by
  obtain ⟨G,hG,_,hnear⟩ := exists_analytic_joint_inverse l p hp
  apply hG.congr
  filter_upwards [hnear] with z hz
  exact (interiorCDF_eq hz.1 hz.2).symm

private theorem standard_logWeight_analytic {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (fun z : ℝ × ℝ ↦
      -log ((interiorCDF z)^(z.1-1) + (1-interiorCDF z)^(z.1-1)))
      (l, quantileExtended l p) := by
  let z := (l, quantileExtended l p)
  have hc : interiorCDF z = p := interiorCDF_eq hp rfl
  have h₁ : 0 < interiorCDF z := hc.symm ▸ hp.1
  have h₂ : 0 < 1-interiorCDF z := sub_pos.mpr (hc.symm ▸ hp.2)
  have A := analytic_CDF (l := l) hp
  have E : AnalyticAt ℝ (fun z : ℝ × ℝ ↦ z.1-1) z := analyticAt_fst.sub analyticAt_const
  have log_rpow {f : ℝ × ℝ → ℝ} (hf : AnalyticAt ℝ f z) (hpos : 0 < f z) :
      AnalyticAt ℝ (fun y ↦ (f y)^(y.1-1)) z := by
    have h : AnalyticAt ℝ (fun y : ℝ × ℝ ↦ exp (log (f y)*(y.1-1))) z :=
      (((analyticAt_log hpos).comp (g := log) (x := z) hf).mul E).rexp
    apply h.congr
    filter_upwards [hf.continuousAt (Ioi_mem_nhds hpos)] with y hy
    exact (rpow_def_of_pos (show 0 < f y from hy) (y.1-1)).symm
  have hsum : AnalyticAt ℝ (fun y : ℝ × ℝ ↦
      (interiorCDF y)^(y.1-1) + (1-interiorCDF y)^(y.1-1)) z :=
    (log_rpow A h₁).add (log_rpow (analyticAt_const.sub A) h₂)
  have hpos : 0 < (interiorCDF z)^(z.1-1) + (1-interiorCDF z)^(z.1-1) :=
    add_pos (rpow_pos_of_pos h₁ _) (rpow_pos_of_pos h₂ _)
  exact ((analyticAt_log hpos).comp (g := log) (x := z) hsum).neg

/-- The interior log density is jointly analytic in shape, location, scale,
and the observation, also on the logistic seam. -/
theorem interior_logDensity_analytic {l m s x p : ℝ} (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : quantileExtended l p = (x-m)/s) :
    AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦
      let u := interiorCDF (z.1,(z.2.2.2-z.2.1)/z.2.2.1);
      -log z.2.2.1 - log (u^(z.1-1) + (1-u)^(z.1-1))) (l,m,s,x) := by
  let z : ℝ × ℝ × ℝ × ℝ := (l,m,s,x)
  have hscale : AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦ z.2.2.1) z :=
    analyticAt_fst.comp (analyticAt_snd.comp analyticAt_snd)
  have hloc : AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦ z.2.1) z :=
    analyticAt_fst.comp analyticAt_snd
  have hobs : AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦ z.2.2.2) z :=
    analyticAt_snd.comp (analyticAt_snd.comp analyticAt_snd)
  have hs' : z.2.2.1 ≠ 0 := hs.ne'
  have hshape : AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦ z.1) z := analyticAt_fst
  have hmap := hshape.prod ((hobs.sub hloc).div hscale hs')
  have h := standard_logWeight_analytic (l := l) hp
  rw [hx] at h
  have hlog := (analyticAt_log hs).comp (g := log) (x := z) hscale
  convert hlog.neg.add (h.comp (x := z) hmap) using 1
  funext q
  simp only [Function.comp_apply, Pi.add_apply, Pi.neg_apply, Pi.div_apply,
    sub_eq_add_neg]

private noncomputable def jac (l p : ℝ) : ℝ := p^(l-1)+(1-p)^(l-1)

private noncomputable def jacDeriv (l p : ℝ) : ℝ := (l-1)*(p^(l-2)-(1-p)^(l-2))

private theorem jac_pos {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) : 0 < jac l p :=
  add_pos (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)

private theorem jac_hasDeriv {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (jac l) (jacDeriv l p) p := by
  have h₁ := hasDerivAt_rpow_const (x := p) (p := l-1) (Or.inl hp.1.ne')
  have h₂ := (hasDerivAt_rpow_const (x := 1-p) (p := l-1)
    (Or.inl (sub_pos.mpr hp.2).ne')).comp p ((hasDerivAt_id p).const_sub 1)
  convert h₁.add h₂ using 1
  · rfl
  · simp only [jacDeriv,show l-1-1=l-2 by ring]
    ring

/-- Interior log density in physical observation coordinates. -/
noncomputable def interiorLogDensity (l m s x : ℝ) : ℝ :=
  let p := interiorCDF (l,(x-m)/s);
  -log s-log (p^(l-1)+(1-p)^(l-1))

private theorem close_inversion {l p u : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1)
    (hu : quantileExtended l p = u) :
    ∀ᶠ z : ℝ × ℝ in 𝓝 (l,u), interiorCDF z ∈ Ioo (0 : ℝ) 1 ∧
      quantileExtended z.1 (interiorCDF z) = z.2 := by
  obtain ⟨G,_,_,h⟩ := exists_analytic_joint_inverse l p hp
  rw [hu] at h
  filter_upwards [h] with z hz
  have he : interiorCDF z = G z := interiorCDF_eq hz.1 hz.2
  rwa [he]

/-- The physical observation derivative at an interior quantile, including
the shape-zero member. -/
theorem interior_score {l m s x p : ℝ} (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : quantileExtended l p = (x-m)/s) :
    HasDerivAt (interiorLogDensity l m s)
      (-((l-1)*(p^(l-2)-(1-p)^(l-2)))/(s*(p^(l-1)+(1-p)^(l-1))^2)) x := by
  let A (t : ℝ) : ℝ × ℝ := (l,(t-m)/s)
  let C (t : ℝ) : ℝ := interiorCDF (A t)
  have ha : AnalyticAt ℝ A x :=
    analyticAt_const.prod ((analyticAt_id.sub analyticAt_const).div_const (c := s))
  have hca : AnalyticAt ℝ interiorCDF (A x) := by
    have h := analytic_CDF (l := l) hp
    rwa [hx] at h
  have hC : AnalyticAt ℝ C x := hca.comp (x := x) ha
  have hCp : C x = p := interiorCDF_eq hp hx
  have hev : (fun t ↦ quantileExtended l (C t)) =ᶠ[𝓝 x] (fun t ↦ (t-m)/s) := by
    have ht := (ha.continuousAt.tendsto.eventually (close_inversion hp hx))
    exact ht.mono fun t ht ↦ ht.2
  have hCd := hC.differentiableAt.hasDerivAt
  have hQd : HasDerivAt (quantileExtended l) (jac l p) (C x) := by
    rw [hCp]
    exact quantile_deriv hp
  have hEq : jac l p * deriv C x = 1/s :=
    ((hQd.comp x hCd).congr_of_eventuallyEq hev.symm).unique
      (((hasDerivAt_id x).sub_const m).div_const s)
  have hpos := jac_pos (l := l) hp
  have hCd' : HasDerivAt C (1 / (s*jac l p)) x := by
    apply hCd.congr_deriv
    apply (eq_div_iff (mul_pos hs hpos).ne').mpr
    calc
      deriv C x * (s*jac l p) = s*(jac l p*deriv C x) := by ring
      _ = 1 := by rw [hEq,mul_div_cancel₀ _ hs.ne']
  have hj : HasDerivAt (jac l) (jacDeriv l p) (C x) := by
    rw [hCp]
    exact jac_hasDeriv hp
  have hlog := ((hj.comp x hCd').log (by change jac l (C x) ≠ 0; rw [hCp]; exact hpos.ne'))
    |>.const_sub (-log s)
  have heq : -jacDeriv l p/(s*(jac l p)^2) =
      -(jacDeriv l p*(1/(s*jac l p))/jac l (C x)) := by
    rw [hCp]
    field_simp [hs.ne',hpos.ne']
  exact hlog.congr_deriv heq.symm

private noncomputable def probabilityRange (l : ℝ) : Set ℝ := quantileExtended l '' Ioo 0 1

private theorem quantile_reflect (l p : ℝ) :
    quantileExtended l (1-p) = -quantileExtended l p := by
  by_cases hl : l = 0
  · simp [quantileExtended,hl,show 1-(1-p)=p by ring]
  · simp [quantileExtended,hl,LocScaleTukeyLambda.quantile,show 1-(1-p)=p by ring]
    ring

private theorem quantile_center (l : ℝ) : quantileExtended l (1/2) = 0 := by
  have h := quantile_reflect l (1/2)
  rw [show (1 : ℝ)-1/2=1/2 by norm_num] at h
  linarith

private theorem range_convex (l : ℝ) : Convex ℝ (probabilityRange l) := by
  apply convex_iff_isPreconnected.mpr
  apply (convex_Ioo (0 : ℝ) 1).isPreconnected.image
  intro p hp
  exact (quantile_deriv hp).continuousAt.continuousWithinAt

private theorem range_reflect {l t : ℝ} (ht : t ∈ probabilityRange l) :
    -t ∈ probabilityRange l := by
  obtain ⟨p,hp,rfl⟩ := ht
  exact ⟨1-p,⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩,quantile_reflect l p⟩

private theorem jac_deriv_nonzero {l p : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hc : p ≠ 1/2) : jacDeriv l p ≠ 0 := by
  unfold jacDeriv
  apply mul_ne_zero (sub_ne_zero.mpr h₁)
  intro he
  have he' := (rpow_left_inj hp.1.le (sub_nonneg.mpr hp.2.le) (sub_ne_zero.mpr h₂)).mp
    (sub_eq_zero.mp he)
  exact hc (by linarith)

private theorem strict_location_separates {l m m' s t : ℝ}
    (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s) (hm : m < m')
    (ht : (t-m)/s ∈ probabilityRange l) (ht' : (t-m')/s ∈ probabilityRange l) :
    let v := (m+m')/2
    (v-m)/s ∈ probabilityRange l ∧ (v-m')/s ∈ probabilityRange l ∧
      deriv (interiorLogDensity l m s) v ≠ deriv (interiorLogDensity l m' s) v := by
  let d := (m'-m)/(2*s)
  have hd : 0 < d := div_pos (sub_pos.mpr hm) (by positivity)
  let v := (m+m')/2
  have hv : (v-m)/s = d := by dsimp [v,d]; field_simp; ring
  have hv' : (v-m')/s = -d := by dsimp [v,d]; field_simp; ring
  have h₀ : (0 : ℝ) ∈ probabilityRange l := ⟨1/2,by norm_num,quantile_center l⟩
  have hD : d ∈ probabilityRange l := by
    have hord := (range_convex l).ordConnected
    by_cases h : v ≤ t
    · have he : d ≤ (t-m)/s := by
        rw [← hv]
        exact div_le_div_of_nonneg_right (sub_le_sub_right h _) hs.le
      exact hord.out h₀ ht ⟨hd.le,he⟩
    · have he : d ≤ -((t-m')/s) := by
        have hh := div_le_div_of_nonneg_right (sub_le_sub_right (le_of_not_ge h) m') hs.le
        rw [hv'] at hh
        linarith
      exact hord.out h₀ (range_reflect ht') ⟨hd.le,he⟩
  have hD' := range_reflect hD
  have hD₀ := hD
  obtain ⟨p,hp,hpd⟩ := hD₀
  have hpc : p ≠ 1/2 := by
    rintro rfl
    exact hd.ne' (hpd.symm.trans (quantile_center l))
  have hpr : 1-p ∈ Ioo 0 1 := ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩
  have hq : quantileExtended l (1-p) = -d := (quantile_reflect l p).trans (congrArg Neg.neg hpd)
  refine ⟨by rw [hv]; exact hD,by rw [hv']; exact hD',?_⟩
  change deriv (interiorLogDensity l m s) v ≠ deriv (interiorLogDensity l m' s) v
  rw [(interior_score hs hp (hpd.trans hv.symm)).deriv,
    (interior_score hs hpr (hq.trans hv'.symm)).deriv]
  change -jacDeriv l p/(s*(jac l p)^2) ≠ -jacDeriv l (1-p)/(s*(jac l (1-p))^2)
  have he : 1-(1-p)=p := by ring
  have hJ : jac l (1-p) = jac l p := by simp [jac,he,add_comm]
  have hJ' : jacDeriv l (1-p) = -jacDeriv l p := by simp [jacDeriv,he]; ring
  intro hcontr
  rw [hJ,hJ'] at hcontr
  have hh := (div_left_inj₀ (mul_pos hs (sq_pos_of_pos (jac_pos hp))).ne').mp hcontr
  exact jac_deriv_nonzero h₁ h₂ hp hpc (by linarith)

private def locationChart (l s : ℝ) : Set ((Fin 1 → ℝ) × ℝ) :=
  {z | (z.2-z.1 0)/s ∈ probabilityRange l}

private theorem open_locationChart (l s : ℝ) : IsOpen (locationChart l s) := by
  rw [isOpen_iff_mem_nhds]
  intro z hz
  obtain ⟨p,hp,hq⟩ := hz
  let A (u : (Fin 1 → ℝ) × ℝ) : ℝ × ℝ := (l,(u.2-u.1 0)/s)
  have hA : Continuous A := by unfold A; fun_prop
  have he : ∀ᶠ u in 𝓝 z, interiorCDF (A u) ∈ Ioo (0 : ℝ) 1 ∧
      quantileExtended l (interiorCDF (A u)) = (u.2-u.1 0)/s :=
    hA.continuousAt.tendsto.eventually (close_inversion hp hq)
  exact he.mono fun u h ↦ ⟨interiorCDF (A u),h.1,h.2⟩

/-- For fixed nonuniform shape and positive scale, ties among strictly
supported location fits in the weighted likelihood form a null set.
The statement applies at three or more variable levels. -/
theorem held_shape_scale_strict {n : ℕ} (hn : 3 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) {l s : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      let D : Set ℝ := {m | ∀ i, ∃ p ∈ Ioo 0 1, quantileExtended l p = (x i-m)/s}
      let L := fun m : ℝ ↦ ∑ i, (w i : ℝ)*interiorLogDensity l m s (x i)
      ∀ a ∈ D, ∀ b ∈ D, IsMaxOn L D a → IsMaxOn L D b → a = b := by
  let P := Fin 1 → ℝ
  let U := locationChart l s
  let f (z : P × ℝ) := interiorLogDensity l (z.1 0) s z.2
  have hf : AnalyticOnNhd ℝ f U := by
    intro z hz
    obtain ⟨p,hp,hx⟩ := hz
    let F (z : P × ℝ) : ℝ × ℝ × ℝ × ℝ := (l,z.1 0,s,z.2)
    have hproj : AnalyticAt ℝ (fun a : P ↦ a 0) z.1 :=
      (proj (0 : Fin 1) : P →L[ℝ] ℝ).analyticAt z.1
    have ha : AnalyticAt ℝ F z := analyticAt_const.prod
      ((hproj.comp (x := z) analyticAt_fst).prod (analyticAt_const.prod analyticAt_snd))
    exact (interior_logDensity_analytic hs hp hx).comp (f := F) (x := z) ha
  have hconn (a b : P) : IsPreconnected {t | (a,t) ∈ U ∧ (b,t) ∈ U} := by
    let Ai (m : ℝ) : ℝ →ᵃ[ℝ] ℝ :=
      { toFun := fun t ↦ (t-m)/s
        linear := (s⁻¹) • LinearMap.id
        map_vadd' := by intro t v; simp; ring }
    have h := (range_convex l).affine_preimage (Ai (a 0))
    have h' := (range_convex l).affine_preimage (Ai (b 0))
    exact (h.inter h').isPreconnected
  have hscore (a : P) (t : ℝ) (ht : (a,t) ∈ U) :
      AE5Weighted.score f a t = deriv (interiorLogDensity l (a 0) s) t := by
    have hpath : HasDerivAt (fun s : ℝ ↦ (a,s)) (0,1) t :=
      (hasDerivAt_const t a).prodMk (hasDerivAt_id t)
    have hd := (hf (a,t) ht).differentiableAt.hasFDerivAt.comp_hasDerivAt t hpath
    exact hd.deriv.symm
  have hsep (a b : P) (hne : a ≠ b) (hex : ∃ t, (a,t) ∈ U ∧ (b,t) ∈ U) :
      ∃ t, (a,t) ∈ U ∧ (b,t) ∈ U ∧ AE5Weighted.score f a t ≠ AE5Weighted.score f b t := by
    have hd : a 0 ≠ b 0 := by
      intro he
      apply hne
      funext i
      have hi : i = 0 := Subsingleton.elim _ _
      rwa [hi]
    obtain ⟨t,hta,htb⟩ := hex
    rcases lt_or_gt_of_ne hd with h | h
    · obtain ⟨ha,hb,hs'⟩ := strict_location_separates h₁ h₂ hs h hta htb
      exact ⟨(a 0+b 0)/2,ha,hb,by rwa [hscore _ _ ha,hscore _ _ hb]⟩
    · obtain ⟨ha,hb,hs'⟩ := strict_location_separates h₁ h₂ hs h htb hta
      exact ⟨(b 0+a 0)/2,hb,ha,by rw [hscore _ _ hb,hscore _ _ ha]; exact hs'.symm⟩
  have hae := AE5Weighted.ae_unique_of_identifiable_germs (by omega : 1+1 < n)
    (open_locationChart l s) hf (c := fun _ ↦ 0) continuousOn_const hconn hsep w hw
  filter_upwards [hae] with x hx D L a ha b hb hAm hBm
  let A (m : ℝ) : P := fun _ ↦ m
  have hwin (m : ℝ) (hm : m ∈ D) (hM : IsMaxOn L D m) :
      UniqueAE.Winner (AE3WeightedChart.domain U)
        (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x (A m) := by
    refine ⟨hm,fun p hp ↦ ?_⟩
    have h := hM (show p 0 ∈ D from hp)
    change L (p 0) ≤ L m at h
    simpa [AE3WeightedChart.likelihood,f,A,L] using h
  exact congrFun (hx (A a) (A b) (hwin a ha hAm) (hwin b hb hBm)) 0

open LocScaleTukeyLambda TLHeldScale

private theorem weight_eq_jac {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    weight l p = (jac l p)⁻¹ := by
  by_cases h : l < 1
  · have ha : 0 < p^(1-l) := rpow_pos_of_pos hp.1 _
    have hb : 0 < (1-p)^(1-l) := rpow_pos_of_pos (sub_pos.mpr hp.2) _
    rw [weight,ite_eq_left h,jac,show l-1 = -(1-l) by ring,
      rpow_neg hp.1.le,rpow_neg (sub_nonneg.mpr hp.2.le)]
    field_simp [(add_pos ha hb).ne',ha.ne',hb.ne']
    ring
  · by_cases h' : l = 1
    · subst l
      norm_num [weight,jac,hp.1.ne',(sub_pos.mpr hp.2).ne']
    · rw [weight,ite_eq_right h,ite_eq_right h',jac,one_div]

/-- On the interior quantile graph the analytic log density equals the
log of the density used by the physical likelihood. -/
theorem interior_logDensity_eq {l m s x p : ℝ} (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : quantileExtended l p = (x-m)/s) :
    interiorLogDensity l m s x = log (weight l p/s) := by
  unfold interiorLogDensity
  rw [interiorCDF_eq hp hx,weight_eq_jac hp,log_div (inv_ne_zero (jac_pos hp).ne') hs.ne',
    log_inv]
  change -log s-log (jac l p) = -log (jac l p)-log s
  ring

private theorem weight_lt_uniform {l p : ℝ} (hl : l < 1) (hp : p ∈ Icc 0 1) :
    weight l p < 1/2 := by
  rw [weight, ite_eq_left hl]
  let a := p^(1-l)
  let b := (1-p)^(1-l)
  have hpow : 0 < 1-l := sub_pos.mpr hl
  have ha : 0 ≤ a := rpow_nonneg hp.1 _
  have hb : 0 ≤ b := rpow_nonneg (sub_nonneg.mpr hp.2) _
  by_cases h : p ∈ Ioo (0 : ℝ) 1
  · have ha₁ : a < 1 := rpow_lt_one h.1.le h.2 hpow
    have hb₁ : b < 1 := rpow_lt_one (sub_nonneg.mpr hp.2) (by linarith [h.1]) hpow
    have hap : 0 < a := rpow_pos_of_pos h.1 _
    have hbp : 0 < b := rpow_pos_of_pos (sub_pos.mpr h.2) _
    change a*b/(a+b) < 1/2
    apply (div_lt_iff₀ (add_pos hap hbp)).mpr
    nlinarith only [mul_lt_mul_of_pos_right ha₁ hbp, mul_lt_mul_of_pos_right hb₁ hap]
  · have he : p = 0 ∨ p = 1 := by
      by_contra! hn
      exact h ⟨lt_of_le_of_ne hp.1 hn.1.symm, lt_of_le_of_ne hp.2 hn.2⟩
    rcases he with rfl | rfl <;> simp [zero_rpow hpow.ne']

private theorem graph_probability {n : ℕ} {x : Fin n → ℝ} {l s : ℝ}
    {q : ℝ × (Fin n → ℝ)} (hq : q ∈ graph x l s) (j : Fin n) :
    q.2 j ∈ Icc 0 1 := by
  by_cases h : l ≤ 0
  · rw [graph, ite_eq_left h] at hq
    exact Ioo_subset_Icc_self (hq j).1
  · rw [graph, ite_eq_right h] at hq
    exact (hq j).1

theorem uniform_compatible {n : ℕ} {x : Fin n → ℝ} {m s : ℝ}
    (hs : 0 < s) :
    (∃ p : Fin n → ℝ, (m,p) ∈ graph x 1 s) ↔ ∀ i, |x i-m| ≤ s := by
  rw [graph,ite_eq_right (by norm_num : ¬ (1 : ℝ) ≤ 0)]
  have H := held_positive_shape_scale_location_graph x (by norm_num : (0 : ℝ) < 1) hs m
  constructor
  · rintro ⟨p,hp⟩ i
    have hq := (hp i).2
    have hb := (hp i).1
    rw [quantile,rpow_one,rpow_one,div_one] at hq
    rw [abs_le]
    constructor <;> nlinarith [mul_nonneg hs.le hb.1,mul_nonneg hs.le (sub_nonneg.mpr hb.2)]
  · intro h
    exact (H.mpr (by simpa using h)).exists

/-- With scale fixed the uniform height strictly dominates every smaller
shape, including shapes below the free-location floor. -/
theorem subuniform_lt {n : ℕ} {x : Fin n → ℝ} (hn : 0 < n) {s l : ℝ} (hs : 0 < s)
    {q : ℝ × (Fin n → ℝ)} (hq : q ∈ graph x l s) (hl : l < 1) :
    graphLikelihood l s q < ∏ _ : Fin n, (1/2 : ℝ)/s := by
  let C := ∏ _ : Fin n, (1/2 : ℝ)/s
  let f : Fin n → ℝ := fun j ↦ weight l (q.2 j) / s
  change (∏ j, f j) < C
  have hnneg (j : Fin n) : 0 ≤ f j := by
    have hp := graph_probability hq j
    unfold f
    rw [weight, ite_eq_left hl]
    have ha := rpow_nonneg hp.1 (1-l)
    have hb := rpow_nonneg (sub_nonneg.mpr hp.2) (1-l)
    exact div_nonneg (div_nonneg (mul_nonneg ha hb) (add_nonneg ha hb)) hs.le
  have hstrict (j : Fin n) : f j < (1/2 : ℝ)/s :=
    div_lt_div_of_pos_right (weight_lt_uniform hl (graph_probability hq j)) hs
  by_cases hzero : ∃ j, f j = 0
  · obtain ⟨j,hj⟩ := hzero
    rw [Finset.prod_eq_zero (Finset.mem_univ j) hj]
    exact Finset.prod_pos (fun _ _ ↦ by positivity)
  · exact Finset.prod_lt_prod_of_nonempty₀
      (fun j _ ↦ lt_of_le_of_ne (hnneg j) (fun h ↦ hzero ⟨j,h.symm⟩))
      (fun j _ ↦ hstrict j) ⟨⟨0,hn⟩, Finset.mem_univ _⟩

/-- If the closed uniform support is feasible at the held positive scale,
the full fitted graph has exactly the uniform maximizing locations.
The statement also covers constant observations and equality at the span limit. -/
theorem held_scale_uniform {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s)
    (hfeasible : ∃ m : ℝ, ∀ i, |x i-m| ≤ s) (l m : ℝ) :
    (∃ p : Fin n → ℝ, (l,m,p) ∈ fittedGraph x s ∧
      IsMaxOn (fittedLikelihood s) (fittedGraph x s) (l,m,p)) ↔
      l = 1 ∧ ∀ i, |x i-m| ≤ s := by
  let C : ℝ := ∏ _ : Fin n, (1/2 : ℝ)/s
  have hgraph (a : ℝ) : (∃ p : Fin n → ℝ, (1,a,p) ∈ fittedGraph x s) ↔
      ∀ i, |x i-a| ≤ s := by
    rw [← uniform_compatible hs]
    constructor
    · rintro ⟨p,hp⟩
      exact ⟨p,hp.2⟩
    · rintro ⟨p,hp⟩
      exact ⟨p,by norm_num, hp⟩
  have hC (a : ℝ) (p : Fin n → ℝ) : fittedLikelihood s (1,a,p) = C := by
    simp [fittedLikelihood, graphLikelihood, weight, C]
  have hlt {q : ℝ × (ℝ × (Fin n → ℝ))} (hq : q ∈ fittedGraph x s) (hl : q.1 < 1) :
      fittedLikelihood s q < C := by
    exact subuniform_lt hn hs hq.2 hl
  constructor
  · rintro ⟨p,hp,hm⟩
    obtain ⟨a,ha⟩ := hfeasible
    obtain ⟨q,hq⟩ := (hgraph a).mpr ha
    have hle := hm hq
    change fittedLikelihood s (1,a,q) ≤ fittedLikelihood s (l,m,p) at hle
    rw [hC] at hle
    rcases (show l ≤ 1 from hp.1.2).eq_or_lt with h | h
    · subst l
      exact ⟨rfl, (hgraph m).mp ⟨p,hp⟩⟩
    · exact ((hlt hp h).not_ge hle).elim
  · rintro ⟨rfl,hm⟩
    obtain ⟨p,hp⟩ := (hgraph m).mpr hm
    refine ⟨p,hp,fun q hq ↦ ?_⟩
    change fittedLikelihood s q ≤ fittedLikelihood s (1,m,p)
    rw [hC]
    rcases (show q.1 ≤ 1 from hq.1.2).eq_or_lt with h | h
    · obtain ⟨l,a,p'⟩ := q
      change l = 1 at h
      subst l
      exact (hC a p').le
    · exact (hlt hq h).le

/-- On the fitted held-scale branch, every sample has a positive fit.
When no location accommodates the uniform, every maximizer is subuniform
and all its quantiles are strictly interior. -/
theorem held_scale_nonuniform {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s)
    (hwide : ¬ ∃ m : ℝ, ∀ i, |x i-m| ≤ s) :
    (∃ q ∈ fittedGraph x s, 0 < fittedLikelihood s q ∧
      IsMaxOn (fittedLikelihood s) (fittedGraph x s) q) ∧
    (∀ q ∈ fittedGraph x s, IsMaxOn (fittedLikelihood s) (fittedGraph x s) q →
      q.1 < 1 ∧ ∀ i, q.2.2 i ∈ Ioo 0 1) := by
  have h := fitted_scale_criterion x hn hs
  refine ⟨h,fun q hq hmax ↦ ?_⟩
  obtain ⟨r,hr,hrp,_⟩ := h
  have hpos := hrp.trans_le (hmax hr)
  have hl : q.1 < 1 := by
    rcases (show q.1 ≤ 1 from hq.1.2).eq_or_lt with he | he
    · exfalso
      apply hwide
      refine ⟨q.2.1,?_⟩
      have hg : q.2 ∈ graph x 1 s := by
        have h := hq.2
        change q.2 ∈ graph x q.1 s at h
        rwa [he] at h
      exact (uniform_compatible hs).mp ⟨q.2.2,hg⟩
    · exact he
  refine ⟨hl,fun i ↦ ?_⟩
  have hb := graph_probability hq.2 i
  by_contra hbad
  have hboundary : q.2.2 i = 0 ∨ q.2.2 i = 1 := by
    by_contra! hh
    exact hbad ⟨lt_of_le_of_ne hb.1 hh.1.symm,lt_of_le_of_ne hb.2 hh.2⟩
  have hzero : weight q.1 (q.2.2 i) = 0 := by
    rcases hboundary with he | he <;> rw [he,weight,ite_eq_left hl] <;>
      simp [zero_rpow (sub_pos.mpr hl).ne']
  change 0 < ∏ j, weight q.1 (q.2.2 j)/s at hpos
  rw [Finset.prod_eq_zero (Finset.mem_univ i) (by simp [hzero])] at hpos
  exact (lt_irrefl _ hpos)

private theorem uniform_likelihood_decreases {n : ℕ} (i : Fin n) {s t : ℝ}
    (hs : 0 < s) (hst : s < t) (m m' : ℝ) (p p' : Fin n → ℝ) :
    graphLikelihood 1 t (m',p') < graphLikelihood 1 s (m,p) := by
  change (∏ j, weight 1 (p' j)/t) < ∏ j, weight 1 (p j)/s
  have hw (a : ℝ) : weight 1 a = 1/2 := by norm_num [weight]
  simp only [hw]
  have ht := hs.trans hst
  exact Finset.prod_lt_prod_of_nonempty₀ (fun _ _ ↦ by positivity)
    (fun _ _ ↦ div_lt_div_of_pos_left (by norm_num) hs hst)
    ⟨i,Finset.mem_univ _⟩

/-- Once a uniform wins with location and scale free, it is the tight
sample-range fit. The hypothesis compares it with every feasible fitted
shape, including uniforms of smaller scale. -/
theorem all_free_uniform_tight {n : ℕ} {x : Fin n → ℝ} (i j : Fin n)
    (hi : ∀ k, x i ≤ x k) (hj : ∀ k, x k ≤ x j) (hij : x i < x j)
    {m s : ℝ} (hs : 0 < s) {p : Fin n → ℝ}
    (hp : (m,p) ∈ graph x 1 s)
    (hmax : ∀ (l t a : ℝ) (q : Fin n → ℝ), l ∈ Icc (-1 : ℝ) 1 → 0 < t →
      (a,q) ∈ graph x l t → graphLikelihood l t (a,q) ≤ graphLikelihood 1 s (m,p)) :
    m = (x i+x j)/2 ∧ s = (x j-x i)/2 := by
  let t := (x j-x i)/2
  let a := (x i+x j)/2
  have ht : 0 < t := by dsimp [t]; linarith
  have hf (k : Fin n) : |x k-a| ≤ t := by
    rw [abs_le]
    dsimp [a,t]
    constructor <;> linarith [hi k,hj k]
  obtain ⟨q,hq⟩ := (uniform_compatible ht).mpr hf
  have h := hmax 1 t a q (by norm_num) ht hq
  have hsle : s ≤ t := by
    by_contra! hlt
    exact (uniform_likelihood_decreases i ht hlt a m q p).not_ge h
  have hcomp := (uniform_compatible hs).mp ⟨p,hp⟩
  have hleft := (abs_le.mp (hcomp i)).1
  have hright := (abs_le.mp (hcomp j)).2
  dsimp [t,a] at *
  exact ⟨by linarith,by linarith⟩

/-- At fixed location, when the data have positive maximum absolute
residual, a winning uniform has scale equal to that residual. -/
theorem held_location_uniform_tight {n : ℕ} {x : Fin n → ℝ} {m s : ℝ}
    (i : Fin n) (hi : ∀ k, |x k-m| ≤ |x i-m|) (hr : 0 < |x i-m|)
    (hs : 0 < s) {p : Fin n → ℝ} (hp : (m,p) ∈ graph x 1 s)
    (hmax : ∀ (l t : ℝ) (q : Fin n → ℝ), l ≤ 1 → 0 < t →
      (m,q) ∈ graph x l t → graphLikelihood l t (m,q) ≤ graphLikelihood 1 s (m,p)) :
    s = |x i-m| := by
  obtain ⟨q,hq⟩ := (uniform_compatible hr).mpr hi
  have h := hmax 1 _ q le_rfl hr hq
  apply le_antisymm _ ((uniform_compatible hs).mp ⟨p,hp⟩ i)
  by_contra! hlt
  exact (uniform_likelihood_decreases i hr hlt m m q p).not_ge h

private theorem graph_of_interior {n : ℕ} {y : Fin n → ℝ} {l s m : ℝ}
    (hs : 0 < s) (p : Fin n → ℝ)
    (hp : ∀ i, p i ∈ Ioo 0 1 ∧ quantileExtended l (p i) = (y i-m)/s) :
    (m,p) ∈ graph y l s := by
  have hq (i : Fin n) : m+s*quantileExtended l (p i) = y i := by
    rw [(hp i).2,mul_div_cancel₀ _ hs.ne']
    ring
  by_cases h : l ≤ 0
  · rw [graph,ite_eq_left h]
    exact fun i ↦ ⟨(hp i).1,hq i⟩
  · rw [graph,ite_eq_right h]
    intro i
    refine ⟨Ioo_subset_Icc_self (hp i).1,?_⟩
    simpa only [quantileExtended,ite_eq_right (show l ≠ 0 by linarith)] using hq i

private theorem graph_interior_of_positive {n : ℕ} {y : Fin n → ℝ} {l s : ℝ} (hl : l < 1)
    (hs : 0 < s) {q : ℝ × (Fin n → ℝ)} (hq : q ∈ graph y l s)
    (hpos : 0 < graphLikelihood l s q) :
    ∀ i, q.2 i ∈ Ioo 0 1 ∧ quantileExtended l (q.2 i) = (y i-q.1)/s := by
  have hp (i : Fin n) : q.2 i ∈ Ioo 0 1 := by
    have hb := graph_probability hq i
    by_contra h
    have he : q.2 i = 0 ∨ q.2 i = 1 := by
      by_contra! hh
      exact h ⟨lt_of_le_of_ne hb.1 hh.1.symm,lt_of_le_of_ne hb.2 hh.2⟩
    have hzero : weight l (q.2 i) = 0 := by
      rcases he with he | he <;> rw [he,weight,ite_eq_left hl] <;>
        simp [zero_rpow (sub_pos.mpr hl).ne']
    change 0 < ∏ j, weight l (q.2 j)/s at hpos
    rw [Finset.prod_eq_zero (Finset.mem_univ i) (by simp [hzero])] at hpos
    exact (lt_irrefl _ hpos)
  intro i
  refine ⟨hp i,(eq_div_iff hs.ne').mpr ?_⟩
  have he : q.1+s*quantileExtended l (q.2 i)=y i := by
    by_cases hh : l ≤ 0
    · rw [graph,ite_eq_left hh] at hq
      exact (hq i).2
    · rw [graph,ite_eq_right hh] at hq
      simpa [quantileExtended,show l ≠ 0 by linarith] using (hq i).2
  linarith only [he,mul_comm s (quantileExtended l (q.2 i))]

private theorem graph_log_eq {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    {l s m : ℝ} (hs : 0 < s) (q : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)
    (hq : ∀ i, q i ∈ Ioo 0 1 ∧ quantileExtended l (q i) =
      (AE5Lomax.expanded w x i-m)/s) :
    log (graphLikelihood l s (m,q)) =
      ∑ i, (w i : ℝ)*interiorLogDensity l m s (x i) := by
  rw [graphLikelihood,Real.log_prod (fun i _ ↦
    div_ne_zero (by rw [weight_eq_jac (hq i).1]; exact inv_ne_zero (jac_pos (hq i).1).ne')
      hs.ne')]
  rw [← AE6Counts.sum_expanded w x (interiorLogDensity l m s)]
  apply Finset.sum_congr rfl
  intro i _
  exact (interior_logDensity_eq hs (hq i).1 (hq i).2).symm

/-- At fixed shape and positive scale, the exact pointwise attainment test
and the two uniform location intervals hold for every nonempty sample.
Subuniform shapes have almost-everywhere singleton positive attainment on
each fixed-count chart with at least three levels. -/
theorem held_shape_scale {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {l s : ℝ} (hs : 0 < s) :
    (l < 1 → 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let y := AE5Lomax.expanded w x
      let D := graph y l s
      let L := graphLikelihood l s
      (∃ p ∈ D, 0 < L p ∧ IsMaxOn L D p) → ∃! p, p ∈ D ∧ 0 < L p ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ, ∀ i j : Fin n, (∀ k, x i ≤ x k) → (∀ k, x k ≤ x j) →
      ((∃ q ∈ graph x l s, 0 < graphLikelihood l s q ∧
        IsMaxOn (graphLikelihood l s) (graph x l s) q) ↔
        if l ≤ 0 then True else if l < 1 then x j-x i < 2*(s/l) else x j-x i ≤ 2*(s/l))) ∧
    ((l = 1 ∨ l = 2) → ∀ (x : Fin n → ℝ) (m : ℝ),
      (∃ p : Fin n → ℝ, (m,p) ∈ heldScaleGraph x l s ∧
        IsMaxOn (graphLikelihood l s) (heldScaleGraph x l s) (m,p)) ↔
        ∀ i, m ∈ Icc (x i-s/l) (x i+s/l)) := by
  refine ⟨?_,fun x i j hi hj ↦ held_shape_scale_criterion x (l := l) hs i j hi hj,
    fun h x m ↦ AE1TukeyLambda.held_uniform_shape_scale_locations x h hs m⟩
  intro hl hn
  have h := held_shape_scale_strict hn w hw hl.ne (by linarith : l ≠ 2) hs
  filter_upwards [h] with x hx y D L ⟨q,hq,hqp,hqm⟩
  let J : Set ℝ := {m | ∀ i, ∃ p ∈ Ioo 0 1, quantileExtended l p = (x i-m)/s}
  let K (m : ℝ) := ∑ i, (w i : ℝ)*interiorLogDensity l m s (x i)
  have phys (r : ℝ × (Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)) (hr : r ∈ D)
      (hrp : 0 < L r) (hrm : IsMaxOn L D r) : r.1 ∈ J ∧ IsMaxOn K J r.1 := by
    have hv := graph_interior_of_positive hl hs hr hrp
    have hm : r.1 ∈ J := by
      intro i
      let j : Σ i, Fin (w i) := ⟨i,⟨0,hw i⟩⟩
      let t := Fintype.equivFin _ j
      refine ⟨r.2 t,(hv t).1,?_⟩
      simpa [y,t,j,AE5Lomax.expanded] using (hv t).2
    refine ⟨hm,fun a ha ↦ ?_⟩
    let p (i : Fin (Fintype.card (Σ i, Fin (w i)))) := interiorCDF (l,(y i-a)/s)
    have hp (i : Fin (Fintype.card (Σ i, Fin (w i)))) :
        p i ∈ Ioo 0 1 ∧ quantileExtended l (p i) = (y i-a)/s := by
      obtain ⟨b,hb,he⟩ := ha ((Fintype.equivFin _).symm i).1
      change quantileExtended l b = (y i-a)/s at he
      have h' : p i = b := interiorCDF_eq hb he
      rw [h']
      exact ⟨hb,he⟩
    have hfeas := graph_of_interior hs p hp
    have hpval : 0 < L (a,p) := by
      apply Finset.prod_pos
      intro i _
      rw [weight_eq_jac (hp i).1]
      exact div_pos (inv_pos.mpr (jac_pos (hp i).1)) hs
    have hbnd := hrm hfeas
    have hh : log (L (a,p)) ≤ log (L r) := log_le_log hpval hbnd
    change log (graphLikelihood l s (a,p)) ≤ log (graphLikelihood l s (r.1,r.2)) at hh
    rw [graph_log_eq w x hs p hp,graph_log_eq w x hs r.2 hv] at hh
    exact hh
  refine ⟨q,⟨hq,hqp,hqm⟩,fun r ⟨hr,hrp,hrm⟩ ↦ ?_⟩
  have hq' := phys q hq hqp hqm
  have hr' := phys r hr hrp hrm
  have he : r.1 = q.1 := hx r.1 hr'.1 q.1 hq'.1 hr'.2 hq'.2
  refine Prod.ext he (funext fun i ↦ ?_)
  have hv := graph_interior_of_positive hl hs hr hrp i
  have hz := graph_interior_of_positive hl hs hq hqp i
  exact (quantile_strictMono l).injOn hv.1 hz.1 (by rw [hv.2,hz.2,he])

private theorem upper_radius {l p : ℝ} (hl : l < 1) (hp : p ∈ Ioo (1/2 : ℝ) 1) :
    |quantileExtended l p| < jac l p / 2 := by
  have inside {z : ℝ} (hz : z ∈ Icc (1/2 : ℝ) p) : z ∈ Ioo (0 : ℝ) 1 :=
    ⟨lt_of_lt_of_le (by norm_num) hz.1,hz.2.trans_lt hp.2⟩
  obtain ⟨t,ht,he⟩ := exists_hasDerivAt_eq_slope (quantileExtended l) (jac l) hp.1
    (fun _ hz ↦ (quantile_deriv (inside hz)).continuousAt.continuousWithinAt)
    (fun _ hz ↦ quantile_deriv (inside (Ioo_subset_Icc_self hz)))
  have sub : Icc t p ⊆ Icc (1/2 : ℝ) p := Icc_subset_Icc_left ht.1.le
  obtain ⟨z,hz,he'⟩ := exists_hasDerivAt_eq_slope (jac l) (jacDeriv l) ht.2
    (fun _ hu ↦ (jac_hasDeriv (inside (sub hu))).continuousAt.continuousWithinAt)
    (fun _ hu ↦ jac_hasDeriv (inside (sub (Ioo_subset_Icc_self hu))))
  have hpos : 0 ≤ jacDeriv l z := mul_nonneg_of_nonpos_of_nonpos (by linarith)
    (sub_nonpos.mpr (rpow_le_rpow_of_nonpos (by linarith [hz.2,hp.2])
      (by linarith [ht.1,hz.1]) (by linarith)))
  have hle : jac l t ≤ jac l p := by
    rw [he'] at hpos
    exact sub_nonneg.mp (by simpa using (le_div_iff₀ (sub_pos.mpr ht.2)).mp hpos)
  have mid : quantileExtended l (1/2) = 0 := by
    simp only [quantileExtended, quantile, show (1 : ℝ) - 1/2 = 1/2 by norm_num,
      sub_self, zero_div, ite_self]
  rw [mid,sub_zero,eq_div_iff (sub_pos.mpr hp.1).ne'] at he
  have hj := jac_pos (l := l) (inside (Ioo_subset_Icc_self ht))
  rw [← he,abs_of_pos (mul_pos hj (sub_pos.mpr hp.1))]
  nlinarith [mul_pos hj (sub_pos.mpr hp.2)]

/-- A point away from the centre has density strictly below the tight
uniform height for every smaller shape, regardless of scale. -/
theorem radius_lt {n : ℕ} {x : Fin n → ℝ} {l s m : ℝ} {q : Fin n → ℝ}
    (hl : l < 1) (hs : 0 < s) (hq : (m, q) ∈ graph x l s) (i : Fin n)
    (hd : 0 < |x i - m|) :
    0 ≤ weight l (q i) / s ∧ weight l (q i) / s < (1/2) / |x i - m| := by
  have hp : q i ∈ Icc (0 : ℝ) 1 := graph_probability hq i
  by_cases h : q i ∈ Ioo (0 : ℝ) 1
  · have eq : m + s * quantileExtended l (q i) = x i := by
      by_cases h0 : l ≤ 0
      · rw [graph,ite_eq_left h0] at hq
        exact (hq i).2
      rw [graph,ite_eq_right h0] at hq
      rw [quantileExtended,ite_eq_right (ne_of_gt (lt_of_not_ge h0))]
      exact (hq i).2
    have e : |x i - m| = s * |quantileExtended l (q i)| := by
      rw [← eq,add_sub_cancel_left,abs_mul,abs_of_pos hs]
    have bound : |quantileExtended l (q i)| < jac l (q i) / 2 := by
      rcases lt_trichotomy (q i) (1/2) with a|a|a
      · have b := upper_radius hl (p := 1-q i) ⟨by linarith,by linarith [h.1]⟩
        have r : quantileExtended l (1-q i) = -quantileExtended l (q i) := by
          simp only [quantileExtended,quantile,sub_sub_cancel]
          split <;> ring
        rw [r,abs_neg] at b
        simpa [jac,add_comm] using b
      · rw [e,a] at hd
        simp only [quantileExtended, quantile, show (1 : ℝ) - 1/2 = 1/2 by norm_num,
          sub_self, zero_div, ite_self, abs_zero, mul_zero, lt_self_iff_false] at hd
      exact upper_radius hl ⟨a,h.2⟩
    have hj := jac_pos (l := l) h
    rw [weight_eq_jac h]
    refine ⟨by positivity,(div_lt_div_iff₀ hs hd).mpr ?_⟩
    rw [e,inv_mul_lt_iff₀ hj]
    nlinarith [mul_lt_mul_of_pos_left bound hs]
  · have ends : q i = 0 ∨ q i = 1 := by
      by_contra! ne
      exact h ⟨lt_of_le_of_ne hp.1 ne.1.symm,lt_of_le_of_ne hp.2 ne.2⟩
    have zero : weight l (q i) = 0 := by
      rcases ends with a|a <;> simp [weight,hl,a,zero_rpow (sub_pos.mpr hl).ne']
    rw [zero,zero_div]
    exact ⟨le_rfl, by positivity⟩

/- A majorant for the increment of a primitive of t^(2b).
Its derivative dominates the integrand by weighted AM–GM. -/
private noncomputable def chord (b p t : ℝ) := (t-p) * p^b * t^b

private theorem chord_bound {b p t : ℝ} (hb : -1 ≤ b) (hb' : b ≤ 0)
    (hp : 0 < p) (ht : 0 < t) :
    ∃ d, HasDerivAt (chord b p) d t ∧ t^(b+b) ≤ d := by
  have h := (((hasDerivAt_id' t).sub_const p).mul_const (p^b)).mul
    (hasDerivAt_rpow_const (x := t) (p := b) (Or.inl ht.ne'))
  refine ⟨_,h,?_⟩
  have am := geom_mean_le_arith_mean2_weighted
    (show 0 ≤ 1+b by linarith) (neg_nonneg.mpr hb') zero_le_one
    (div_nonneg hp.le ht.le) (by ring)
  rw [one_rpow,one_mul,rpow_neg (by positivity),div_rpow hp.le ht.le,inv_div] at am
  have hle := (div_le_iff₀ (rpow_pos_of_pos hp b)).mp am
  rw [rpow_add ht,rpow_sub_one ht.ne']
  calc
    _ ≤ ((1+b)*1 + -b*(p/t)) * p^b * t^b :=
      mul_le_mul_of_nonneg_right hle (rpow_pos_of_pos ht b).le
    _ = _ := by field_simp; ring

private theorem increment {l p q : ℝ} (hl : -1 ≤ l) (hu : l ≤ 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hq : q ∈ Ioo (0 : ℝ) 1) (lt : p < q) :
    (quantileExtended l q - quantileExtended l p)^2 < jac l p * jac l q := by
  let b := (l-1)/2
  have hb : -1 ≤ b := by unfold b; linarith
  have hb' : b ≤ 0 := by unfold b; linarith
  have e : l-1 = b+b := by unfold b; ring
  let F (t : ℝ) := chord b p t - chord b (1-p) (1-t) - quantileExtended l t
  have hd (t) (ht : t ∈ Ioo (0 : ℝ) 1) : ∃ d, HasDerivAt F d t ∧ 0 ≤ d := by
    obtain ⟨a,ha,la⟩ := chord_bound hb hb' hp.1 ht.1
    obtain ⟨c,hc,lc⟩ := chord_bound hb hb' (sub_pos.mpr hp.2) (sub_pos.mpr ht.2)
    refine ⟨_,(ha.sub (hc.comp t ((hasDerivAt_id' t).const_sub 1))).sub
      (quantile_deriv (l := l) ht),?_⟩
    rw [e]
    linarith
  have mono : MonotoneOn F (Ioo (0 : ℝ) 1) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ioo _ _)
    · exact fun t ht ↦ (hd t ht).choose_spec.1.continuousAt.continuousWithinAt
    · exact fun t ht ↦
        (hd t (interior_subset ht)).choose_spec.1.differentiableAt.differentiableWithinAt
    intro t ht
    obtain ⟨d,h,h'⟩ := hd t (interior_subset ht)
    rwa [h.deriv]
  have H := mono hp hq lt.le
  simp only [F,chord,sub_self,zero_mul] at H
  have pos := sub_pos.mpr (quantile_strictMono l hp hq lt)
  have dot : quantileExtended l q - quantileExtended l p <
      p^b * q^b + (1-p)^b * (1-q)^b := by
    have gap : 0 < 1 - (q-p) := by linarith [hp.1,hq.2]
    have a := mul_pos gap (mul_pos (rpow_pos_of_pos hp.1 b) (rpow_pos_of_pos hq.1 b))
    have c := mul_pos gap (mul_pos (rpow_pos_of_pos (sub_pos.mpr hp.2) b)
      (rpow_pos_of_pos (sub_pos.mpr hq.2) b))
    linarith
  refine lt_of_lt_of_le (pow_lt_pow_left₀ dot pos.le (by decide : (2:ℕ) ≠ 0)) ?_
  unfold jac
  rw [e,rpow_add hp.1,rpow_add hq.1,rpow_add (sub_pos.mpr hp.2),rpow_add (sub_pos.mpr hq.2)]
  nlinarith only [sq_nonneg (p^b * (1-q)^b - (1-p)^b * q^b)]

/-- Two distinct observations at any common location and scale. -/
theorem pair_lt {n : ℕ} {x : Fin n → ℝ} {l s m : ℝ} {q : Fin n → ℝ}
    (hl : -1 ≤ l) (hu : l < 1) (hs : 0 < s) (hq : (m, q) ∈ graph x l s)
    {i j : Fin n} (lt : x i < x j) :
    0 ≤ weight l (q i) / s ∧ 0 ≤ weight l (q j) / s ∧
    weight l (q i) / s * (weight l (q j) / s) < (1 / (x j - x i))^2 := by
  have point (k : Fin n) : 0 ≤ weight l (q k) / s ∧
      (weight l (q k) = 0 ∨ q k ∈ Ioo (0 : ℝ) 1) := by
    by_cases h : q k ∈ Ioo (0 : ℝ) 1
    · have hj := jac_pos (l := l) h
      exact ⟨by rw [weight_eq_jac h]; positivity,Or.inr h⟩
    have hp : q k ∈ Icc (0 : ℝ) 1 := graph_probability hq k
    have ends : q k = 0 ∨ q k = 1 := by
      by_contra! ne
      exact h ⟨lt_of_le_of_ne hp.1 ne.1.symm,lt_of_le_of_ne hp.2 ne.2⟩
    have zero : weight l (q k) = 0 := by
      rcases ends with a|a <;> simp [weight,hu,a,zero_rpow (sub_pos.mpr hu).ne']
    exact ⟨by rw [zero,zero_div],Or.inl zero⟩
  have dx := sub_pos.mpr lt
  refine ⟨(point i).1,(point j).1,?_⟩
  rcases (point i).2 with z|hi
  · rw [z,zero_div,zero_mul]; positivity
  rcases (point j).2 with z|hj
  · rw [z,zero_div,mul_zero]; positivity
  have eq (k : Fin n) : m + s * quantileExtended l (q k) = x k := by
    by_cases h0 : l ≤ 0
    · rw [graph,ite_eq_left h0] at hq
      exact (hq k).2
    rw [graph,ite_eq_right h0] at hq
    rw [quantileExtended,ite_eq_right (ne_of_gt (lt_of_not_ge h0))]
    exact (hq k).2
  have gap : x j - x i = s * (quantileExtended l (q j) - quantileExtended l (q i)) := by
    rw [← eq i,← eq j]; ring
  have ord : q i < q j := by
    by_contra! h
    have bad := mul_nonpos_of_nonneg_of_nonpos hs.le
      (sub_nonpos.mpr ((quantile_strictMono l).monotoneOn hj hi h))
    exact dx.not_ge (gap.trans_le bad)
  have a := jac_pos (l := l) hi
  have b := jac_pos (l := l) hj
  have cmp := mul_lt_mul_of_pos_left (increment hl hu.le hi hj ord) (sq_pos_of_pos hs)
  rw [← mul_pow,← gap] at cmp
  rw [weight_eq_jac hi,weight_eq_jac hj]
  field_simp
  linarith


end UnivariateML.AE10TukeyLambda

end
