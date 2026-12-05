module

public import Asymptotics.Families.ParetoClanEdgeScore
public import Asymptotics.Basic.Argmax
import Mathlib.Analysis.Calculus.Deriv.Slope

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.ParetoClanEdgeFit

open ParetoClanEdgeScore
local notation "V" => GB2.Parameter

noncomputable def radius (n k : ℕ) :=
  ((k:ℝ)+1)/Endpoint.criticalRate n

noncomputable def likelihood {n : ℕ} (p : V) (x : Fin n → ℝ) (t : ℝ) :=
  ∏ i, ParetoClanMoving.density (-t) (p 3) (p 0) (p 1) (p 2) (x i)

theorem likelihood_continuous {n : ℕ} {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1) :
    Continuous (fun w : (Fin n → ℝ)×ℝ ↦ likelihood p w.1 w.2) := by
  have hα : 1<p 1*p 0 := by simpa only [mul_comm (p 1) (p 0)] using ha
  unfold likelihood
  apply continuous_finsetProd
  intro i _
  simp_rw [ParetoClanMoving.density_eq hp.2.2.2 hp.1 hα]
  have hgap : Continuous (fun w : (Fin n→ℝ)×ℝ ↦ max (w.1 i- -w.2) 0) :=
    ((continuous_apply i).comp continuous_fst |>.sub continuous_snd.neg).max continuous_const
  have hden (w : (Fin n → ℝ)×ℝ) : 0<1+(p 3)^(-(p 0))*(max (w.1 i- -w.2) 0)^(p 0) :=
    add_pos_of_pos_of_nonneg one_pos (mul_nonneg (Real.rpow_nonneg hp.2.2.2.le _)
      (Real.rpow_nonneg (le_max_right _ _) _))
  apply Continuous.div
  · exact continuous_const.mul (hgap.rpow_const (fun _ ↦ Or.inr (by linarith)))
  · exact (continuous_const.add (continuous_const.mul (hgap.rpow_const
      (fun _ ↦ Or.inr hp.1.le)))).rpow_const (fun w ↦ Or.inl (hden w).ne')
  · intro w
    exact (Real.rpow_pos_of_pos (hden w) _).ne'

def good {n : ℕ} (p : V) (k : ℕ) (x : Fin n → ℝ) : Prop :=
  0<radius n k ∧ (∀ i,2*radius n k<x i) ∧
    shiftBound p*(∑ i,(x i)^(edgePower p-2)) < (∑ i,(x i)⁻¹^2)/4 ∧
    0<∑ i,outwardScore p (x i-radius n k) ∧
    (∑ i,outwardScore p (x i+radius n k))<0

theorem good_measurable {n : ℕ} (p : V) (k : ℕ) :
    MeasurableSet {x : Fin n → ℝ | good p k x} := by
  have hm : Measurable (outwardScore p) :=
    ((ParetoClanThreshold.score_continuous p).neg.measurable.comp measurable_log)
  unfold good
  have h : MeasurableSet {x : Fin n → ℝ | ∀ i,2*radius n k<x i} := by
    rw [show {x : Fin n → ℝ | ∀ i,2*radius n k<x i} =
        ⋂ i : Fin n,{x : Fin n → ℝ | 2*radius n k<x i} by ext x; simp]
    exact MeasurableSet.iInter fun i ↦ measurableSet_lt measurable_const (measurable_pi_apply i)
  have h1 : Measurable (fun x : Fin n → ℝ ↦ shiftBound p*(∑ i,(x i)^(edgePower p-2))) := by fun_prop
  have h2 : Measurable (fun x : Fin n → ℝ ↦ (∑ i,(x i)⁻¹^2)/4) := by fun_prop
  have h3 : Measurable (fun x : Fin n → ℝ ↦ ∑ i,outwardScore p (x i-radius n k)) := by fun_prop
  have h4 : Measurable (fun x : Fin n → ℝ ↦ ∑ i,outwardScore p (x i+radius n k)) := by fun_prop
  have h0 : MeasurableSet {x : Fin n→ℝ | 0<radius n k} := by
    by_cases h : 0<radius n k <;> simp [h]
  exact h0.inter (h.inter ((measurableSet_lt h1 h2).inter
    ((measurableSet_lt measurable_const h3).inter (measurableSet_lt h4 measurable_const))))

theorem log_eq_likelihood {n : ℕ} (p : V) (x : Fin n → ℝ) {t : ℝ}
    (hx : ∀ i,0<x i+t) : exp (localLogLikelihood p x t)=likelihood p x t := by
  unfold localLogLikelihood likelihood
  rw [Real.exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  exact Real.exp_log (ParetoClanMoving.density_pos (by linarith [hx i]))

theorem strict_max_of_root {n : ℕ} (p : V) (x : Fin n→ℝ) {δ t : ℝ}
    (hx : ∀ i,2*δ<x i) (hδ : 0<δ)
    (hanti : StrictAntiOn (fun u ↦ ∑ i,outwardScore p (x i+u)) (Icc (-δ) δ))
    (ht : t∈Ioo (-δ) δ) (hroot : (∑ i,outwardScore p (x i+t))=0)
    (u : ℝ) (hu : u∈Icc (-δ) δ) (hne : u≠t) :
    localLogLikelihood p x u<localLogLikelihood p x t := by
  rcases lt_or_gt_of_ne hne with hlt | hgt
  · have hmono : StrictMonoOn (localLogLikelihood p x) (Icc u t) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
      · intro v hv
        exact (localLogLikelihood_deriv p x (fun i ↦ by linarith [hx i,hu.1,hv.1])).continuousAt.continuousWithinAt
      · intro v hv
        rw [interior_Icc] at hv
        rw [(localLogLikelihood_deriv p x (fun i ↦ by linarith [hx i,hu.1,hv.1])).deriv]
        have h := hanti (show v∈Icc (-δ) δ from ⟨by linarith [hu.1,hv.1],
          by linarith [hv.2,ht.2]⟩) ⟨ht.1.le,ht.2.le⟩ hv.2
        simpa [hroot] using h
    exact hmono ⟨le_rfl,hlt.le⟩ ⟨hlt.le,le_rfl⟩ hlt
  · have hmono : StrictAntiOn (localLogLikelihood p x) (Icc t u) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
      · intro v hv
        exact (localLogLikelihood_deriv p x (fun i ↦ by linarith [hx i,ht.1,hv.1])).continuousAt.continuousWithinAt
      · intro v hv
        rw [interior_Icc] at hv
        rw [(localLogLikelihood_deriv p x (fun i ↦ by linarith [hx i,ht.1,hv.1])).deriv]
        have h := hanti ⟨ht.1.le,ht.2.le⟩ (show v∈Icc (-δ) δ from
          ⟨by linarith [ht.1,hv.1],by linarith [hu.2,hv.2]⟩) hv.1
        simpa [hroot] using h
    exact hmono ⟨le_rfl,hgt.le⟩ ⟨hgt.le,le_rfl⟩ hgt

theorem argmax_good {n : ℕ} {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (k : ℕ) (x : Fin n→ℝ) (hg : good p k x) {t : ℝ}
    (ht : t∈Icc (-(radius n k)) (radius n k))
    (hm : IsMaxOn (likelihood p x) (Icc (-(radius n k)) (radius n k)) t) :
    t∈Ioo (-(radius n k)) (radius n k) ∧
      IsLocalMax (localLogLikelihood p x) t ∧
      (∑ i,outwardScore p (x i+t))=0 := by
  let δ := radius n k
  have hδ : 0<δ := hg.1
  have hx (i : Fin n) : 2*δ<x i := hg.2.1 i
  have hcurv := hg.2.2.1
  have hanti := critical_score_strictAnti hp ha x hδ hx hcurv
  have hs₁ : 0<∑ i,outwardScore p (x i+(-δ)) := by
    simpa only [← sub_eq_add_neg] using hg.2.2.2.1
  have hs₂ := hg.2.2.2.2
  obtain ⟨u,hu,hl,hr⟩ := local_max_of_bracket p x (show -δ<δ by linarith)
    (fun i ↦ by linarith [hx i]) hs₁ hs₂
  have he : t=u := by
    by_contra hne
    have hlt := strict_max_of_root p x hx hδ hanti hu hr t ht hne
    have hlt' := exp_lt_exp.mpr hlt
    rw [log_eq_likelihood p x (fun i ↦ by linarith [hx i,ht.1]),
      log_eq_likelihood p x (fun i ↦ by linarith [hx i,hu.1])] at hlt'
    exact hlt'.not_ge (hm ⟨hu.1.le,hu.2.le⟩)
  exact he.symm ▸ ⟨hu,hl,hr⟩

theorem bracket_argmax {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2) (n k : ℕ) :
    ∃ a : (Fin n→ℝ)→ℝ, Measurable a ∧ ∀ x,
      a x∈Icc (-(radius n k)) (radius n k) ∧
      IsMaxOn (likelihood p x) (Icc (-(radius n k)) (radius n k)) (a x) := by
  have hδ : 0≤radius n k := div_nonneg (by positivity) (Real.sqrt_nonneg _)
  exact exists_measurable_argmax_on_compact isCompact_Icc
    (nonempty_Icc.mpr (by linarith)) (likelihood_continuous hp (by rw [ha]; norm_num))

noncomputable def bracketFit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2) (n k : ℕ) :
    (Fin n→ℝ)→ℝ := (bracket_argmax hp ha n k).choose

theorem bracketFit_measurable {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2) (n k : ℕ) :
    Measurable (bracketFit hp ha n k) := (bracket_argmax hp ha n k).choose_spec.1

theorem bracketFit_root {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2) (n k : ℕ)
    (x : Fin n→ℝ) (hg : good p k x) :
    bracketFit hp ha n k x∈Ioo (-(radius n k)) (radius n k) ∧
      IsLocalMax (localLogLikelihood p x) (bracketFit hp ha n k x) ∧
      (∑ i,outwardScore p (x i+bracketFit hp ha n k x))=0 :=
  argmax_good hp ha k x hg ((bracket_argmax hp ha n k).choose_spec.2 x).1
    ((bracket_argmax hp ha n k).choose_spec.2 x).2

noncomputable def fitData {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2) (n : ℕ) :
    (Fin n→ℝ)→ℝ := SupportEdge.firstGood (good p) (bracketFit hp ha n)

theorem fitData_measurable {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2) (n : ℕ) :
    Measurable (fitData hp ha n) :=
  SupportEdge.firstGood_measurable _ _ (good_measurable p) (bracketFit_measurable hp ha n)

theorem fitData_root {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    {n k : ℕ} (x : Fin n→ℝ) (hg : good p k x) :
    fitData hp ha n x∈Ioo (-(radius n k)) (radius n k) ∧
      IsLocalMax (localLogLikelihood p x) (fitData hp ha n x) ∧
      (∑ i,outwardScore p (x i+fitData hp ha n x))=0 := by
  obtain ⟨j,hjk,hgj,he⟩ := SupportEdge.firstGood_spec (good p) (bracketFit hp ha n) hg
  have h := bracketFit_root hp ha n j x hgj
  have hr : 0<Endpoint.criticalRate n := by
    by_contra! hbad
    have h := div_nonpos_of_nonneg_of_nonpos (show 0≤(k:ℝ)+1 by positivity) hbad
    exact hg.1.not_ge h
  have hδ : radius n j≤radius n k :=
    div_le_div_of_nonneg_right (by linarith [show (j:ℝ)≤k from Nat.cast_le.mpr hjk]) hr.le
  change fitData hp ha n x=bracketFit hp ha n j x at he
  rw [he]
  exact ⟨⟨(neg_le_neg hδ).trans_lt h.1.1,h.1.2.trans_le hδ⟩,h.2⟩

theorem good_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) (v : ℝ) (η : ℝ≥0∞) (hη : 0<η) :
    ∃ k : ℕ, |v|<(k:ℝ)+1 ∧ ∀ᶠ n : ℕ in atTop,
      P {w | ¬good p k (fun i : Fin n ↦ sample.obs i w)}<η := by
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by norm_num⟩
  obtain ⟨M,hM,hE⟩ := critical_local_existence hp ha sample (η/2) hhalf
  obtain ⟨k,hk⟩ := exists_nat_gt (max M |v|)
  have hkM : M<(k:ℝ)+1 := by linarith [le_max_left M |v|]
  have hkv : |v|<(k:ℝ)+1 := by linarith [le_max_right M |v|]
  refine ⟨k,hkv,?_⟩
  let r := Endpoint.criticalRate
  let F (n : ℕ) := {w | ¬ ((∀ i : Fin n,2*((k:ℝ)+1)/r n<sample.obs i w) ∧
      shiftBound p*(∑ i : Fin n,(sample.obs i w)^(edgePower p-2)) <
        (∑ i : Fin n,(sample.obs i w)⁻¹^2)/4)}
  have hF := critical_curvature_event hp ha sample ((k:ℝ)+1) (by positivity)
  have hF' : ∀ᶠ n in atTop, P (F n)<η/2 := by
    have h : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := by
      have H := ENNReal.continuous_ofReal.continuousAt.tendsto.comp hF
      rw [ENNReal.ofReal_zero] at H
      refine H.congr fun n ↦ ?_
      exact ENNReal.ofReal_toReal (measure_ne_top _ _)
    exact h.eventually (Iio_mem_nhds hhalf)
  filter_upwards [hE,hF',Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hEn hFn hr
  let E := {w | ¬ ∃ t∈Ioo (-M/r n) (M/r n),
      (∀ i : Fin n,0<sample.obs i w+t) ∧
      IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) t ∧
      (∑ i : Fin n,outwardScore p (sample.obs i w+t))=0}
  have hsub : {w | ¬good p k (fun i : Fin n ↦ sample.obs i w)}⊆E∪F n := by
    intro w hw
    by_contra hb
    have hf : (∀ i : Fin n,2*((k:ℝ)+1)/r n<sample.obs i w) ∧
        shiftBound p*(∑ i : Fin n,(sample.obs i w)^(edgePower p-2)) <
        (∑ i : Fin n,(sample.obs i w)⁻¹^2)/4 := by
      by_contra h
      exact hb (Or.inr h)
    have he : ∃ t∈Ioo (-M/r n) (M/r n),
        (∀ i : Fin n,0<sample.obs i w+t) ∧
        IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) t ∧
        (∑ i : Fin n,outwardScore p (sample.obs i w+t))=0 := by
      by_contra h
      exact hb (Or.inl h)
    obtain ⟨t,ht,hfeas,hmax,hroot⟩ := he
    let δ := radius n k
    have hδ : 0<δ := div_pos (by positivity) hr
    have hδ' : M/r n<δ := div_lt_div_of_pos_right hkM hr
    have hx (i : Fin n) : 2*δ<sample.obs i w := by simpa [δ,radius,mul_div_assoc] using hf.1 i
    have hanti := critical_score_strictAnti hp ha (fun i : Fin n ↦ sample.obs i w) hδ hx hf.2
    have ht' : t∈Ioo (-δ) δ := ⟨(neg_lt_neg hδ').trans (by simpa only [neg_div] using ht.1),ht.2.trans hδ'⟩
    have hs₁ := hanti (show -δ∈Icc (-δ) δ from ⟨le_rfl,by linarith⟩)
      ⟨ht'.1.le,ht'.2.le⟩ ht'.1
    have hs₂ := hanti ⟨ht'.1.le,ht'.2.le⟩ (show δ∈Icc (-δ) δ from ⟨by linarith,le_rfl⟩) ht'.2
    apply hw
    refine ⟨hδ,hx,hf.2,?_,?_⟩
    · simpa only [← sub_eq_add_neg,hroot] using hs₁
    · simpa only [hroot] using hs₂
  exact (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt
    ((ENNReal.add_lt_add hEn hFn).trans_eq (ENNReal.add_halves η)))

noncomputable def fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}
    (hp : p∈GB2.domain) (ha : p 0*p 1=2) (sample : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) :=
  fitData hp ha n (fun i : Fin n ↦ sample.obs i w)

theorem fit_aemeasurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}
    (hp : p∈GB2.domain) (ha : p 0*p 1=2) (sample : IIDSample P (distanceLaw p)) (n : ℕ) :
    AEMeasurable (fit hp ha sample n) P :=
  (fitData_measurable hp ha n).comp_aemeasurable
    (AEMeasurable.of_eval (fun i : Fin n ↦ (sample.law i).aemeasurable))

theorem fit_localMax_prob {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) :
    Tendsto (fun n : ℕ ↦ P {w | ¬ ((∀ i : Fin n,0<sample.obs i w+fit hp ha sample n w) ∧
      IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) (fit hp ha sample n w) ∧
      (∑ i : Fin n,outwardScore p (sample.obs i w+fit hp ha sample n w))=0)}) atTop (𝓝 0) := by
  rw [tendsto_order]
  refine ⟨fun a ha ↦ (ha.not_ge bot_le).elim,?_⟩
  intro η hη
  obtain ⟨k,hk,hG⟩ := good_probability hp ha sample 0 η hη
  filter_upwards [hG] with n hn
  apply (measure_mono ?_).trans_lt hn
  intro w hw hg
  have H := fitData_root hp ha (fun i : Fin n ↦ sample.obs i w) hg
  apply hw
  refine ⟨fun i ↦ ?_,H.2⟩
  change 0<sample.obs i w+fitData hp ha n (fun i : Fin n ↦ sample.obs i w)
  linarith [hg.1,hg.2.1 i,H.1.1]

theorem fit_tail_on_good {n k : ℕ} {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (x : Fin n→ℝ) (hg : good p k x) (v : ℝ) (hv : |v|<(k:ℝ)+1)
    (hr : 0<Endpoint.criticalRate n) :
    v<Endpoint.criticalRate n*fitData hp ha n x ↔
      0<(∑ i,outwardScore p (x i+v/Endpoint.criticalRate n)) := by
  let δ := radius n k
  let r := Endpoint.criticalRate n
  have hanti := critical_score_strictAnti hp ha x hg.1 hg.2.1 hg.2.2.1
  have H := fitData_root hp ha x hg
  have hf : fitData hp ha n x∈Icc (-δ) δ := ⟨H.1.1.le,H.1.2.le⟩
  have hv' : v/r∈Icc (-δ) δ := by
    refine ⟨?_,?_⟩
    · rw [show -δ=-((k:ℝ)+1)/r by unfold δ radius r; rw [neg_div]]
      exact div_le_div_of_nonneg_right (by linarith [neg_abs_le v]) hr.le
    · exact div_le_div_of_nonneg_right (by linarith [le_abs_self v]) hr.le
  rw [mul_comm r,← div_lt_iff₀ hr]
  constructor
  · intro h
    simpa only [H.2.2] using hanti hv' hf h
  · intro h
    by_contra! hbad
    rcases hbad.eq_or_lt with he | hlt
    · rw [← he,H.2.2] at h
      exact (lt_irrefl _ h)
    · have hh := hanti hf hv' hlt
      linarith [H.2.2]

theorem score_tail_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) (v : ℝ) :
    Tendsto (fun n : ℕ ↦ P.real {w | 0<(∑ i : Fin n,
      outwardScore p (sample.obs i w+v/Endpoint.criticalRate n))}) atTop
      (𝓝 ((gaussianReal 0 ((ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2)⁻¹).toNNReal).real
        (Ioi v))) := by
  let c := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2
  have hc : 0<c := div_pos (exp_pos _) (by norm_num)
  let r := Endpoint.criticalRate
  let S (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n))/r n
  let g (x : ℝ) := c⁻¹*x+v
  let G := gaussianReal 0 c⁻¹.toNNReal
  have hS : TendstoInDistribution S atTop id (fun _ ↦ P) (gaussianReal (-c*v) c.toNNReal) :=
    critical_local_score hp ha sample v
  have hg : Continuous g := by unfold g; fun_prop
  have hmap : (gaussianReal (-c*v) c.toNNReal).map g=G := by
    change (gaussianReal (-c*v) c.toNNReal).map ((·+v) ∘ (c⁻¹*·))=_
    rw [← Measure.map_map (by fun_prop) (by fun_prop),gaussianReal_map_const_mul,gaussianReal_map_add_const]
    have hmean : c⁻¹*(-c*v)+v=0 := by field_simp [hc.ne']; ring
    rw [hmean]
    congr 1
    apply NNReal.eq
    simp [Real.coe_toNNReal _ hc.le,Real.coe_toNNReal _ (inv_nonneg.mpr hc.le)]
    field_simp [hc.ne']
  have hY : TendstoInDistribution (fun n w ↦ g (S n w)) atTop id (fun _ ↦ P) G := by
    have H := hS.continuous_comp hg
    exact ⟨H.forall_aemeasurable,aemeasurable_id,by
      simpa only [Function.comp_def,id_eq,Measure.map_id,hmap] using H.tendsto⟩
  have hG : c⁻¹.toNNReal≠0 := ne_of_gt (Real.toNNReal_pos.mpr (inv_pos.mpr hc))
  let := nullSingletonClass_gaussianReal (μ:=0) hG
  have hfront : G (frontier (Ioi v))=0 := by rw [frontier_Ioi]; exact measure_singleton _
  have hh := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
    hY.tendsto (E:=Ioi v) (by simpa only [ProbabilityMeasure.coe_mk,Measure.map_id] using hfront)
  simp only [ProbabilityMeasure.coe_mk,Measure.map_id] at hh
  have hh' := (ENNReal.continuousAt_toReal (measure_ne_top G (Ioi v))).tendsto.comp hh
  refine (show Tendsto (fun n ↦ ((P.map (fun w ↦ g (S n w))) (Ioi v)).toReal) atTop
    (𝓝 (G.real (Ioi v))) from hh').congr' ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn
  rw [Measure.map_apply_of_aemeasurable (hY.forall_aemeasurable n) measurableSet_Ioi,← Measure.real]
  congr 1
  ext w
  change v<c⁻¹*S n w+v ↔ _
  rw [lt_add_iff_pos_left,mul_pos_iff_of_pos_left (inv_pos.mpr hc)]
  unfold S
  rw [div_pos_iff_of_pos_right hn]
  change (0<∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n)) ↔
    0<∑ i : Fin n,outwardScore p (sample.obs i w+v/r n)
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (sample.obs i w+v/r n))]

theorem critical_fit_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*fit hp ha sample n w)
      atTop id (fun _ ↦ P)
      (gaussianReal 0 ((ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2)⁻¹).toNNReal) := by
  apply Threshold.distribution_of_tails (fun n ↦ (fit_aemeasurable hp ha sample n).const_mul _)
  intro v
  let A (n : ℕ) := {w | v<Endpoint.criticalRate n*fit hp ha sample n w}
  let B (n : ℕ) := {w | 0<(∑ i : Fin n,outwardScore p (sample.obs i w+v/Endpoint.criticalRate n))}
  let z := (gaussianReal 0 ((ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2)⁻¹).toNNReal).real (Ioi v)
  have hB : Tendsto (fun n ↦ P.real (B n)) atTop (𝓝 z) := score_tail_limit hp ha sample v
  have hD : Tendsto (fun n ↦ P.real (A n)-P.real (B n)) atTop (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    obtain ⟨k,hk,hG⟩ := good_probability hp ha sample v (ENNReal.ofReal (ε/2)) (by positivity)
    filter_upwards [hG,Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn hr
    let C := {w | ¬good p k (fun i : Fin n ↦ sample.obs i w)}
    have hC : P.real C<ε/2 := by
      have h := (ENNReal.toReal_lt_toReal (measure_ne_top P C) ENNReal.ofReal_ne_top).mpr hn
      rwa [ENNReal.toReal_ofReal (by positivity)] at h
    have hsub₁ : A n⊆B n∪C := by
      intro w hw
      by_cases hg : good p k (fun i : Fin n ↦ sample.obs i w)
      · exact Or.inl ((fit_tail_on_good hp ha _ hg v hk hr).mp hw)
      · exact Or.inr hg
    have hsub₂ : B n⊆A n∪C := by
      intro w hw
      by_cases hg : good p k (fun i : Fin n ↦ sample.obs i w)
      · exact Or.inl ((fit_tail_on_good hp ha _ hg v hk hr).mpr hw)
      · exact Or.inr hg
    have h1 := (measureReal_mono (μ:=P) hsub₁).trans (measureReal_union_le _ _)
    have h2 := (measureReal_mono (μ:=P) hsub₂).trans (measureReal_union_le _ _)
    rw [Real.dist_eq,sub_zero,abs_lt]
    constructor <;> linarith
  have h := hD.add hB
  rw [zero_add] at h
  exact h.congr fun n ↦ by
    change P.real (A n)-P.real (B n)+P.real (B n)=_
    rw [sub_add_cancel]
    rfl

end Asymptotics.ParetoClanEdgeFit
