module

public import Asymptotics.Families.ParetoClanFractionalResidual
public import Asymptotics.Families.ParetoClanEdgeFit
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ParetoClanFractionalFit
open ParetoClanEdgeScore ParetoClanFractionalScore
local notation "V" => GB2.Parameter

noncomputable def cutoff (p : V) :=
  ((exponent p-1)/(2*derivativeBound p))^(edgePower p)⁻¹

noncomputable def curvatureBound (p : V) :=
  derivativeBound p*(cutoff p)^(edgePower p-2)

theorem cutoff_pos {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) :
    0<cutoff p :=
  Real.rpow_pos_of_pos (div_pos (sub_pos.mpr ha) (mul_pos two_pos (derivativeBound_pos hp))) _

theorem curvatureBound_pos {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) :
    0<curvatureBound p :=
  mul_pos (derivativeBound_pos hp) (Real.rpow_pos_of_pos (cutoff_pos hp ha) _)

theorem residualDerivative_split {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    {d : ℝ} (hd : 0<d) :
    |residualDerivative p d|≤(exponent p-1)/2*d⁻¹^2+curvatureBound p := by
  have hc := cutoff_pos hp ha
  have hβ := (edgePower_pos hp).1
  have hC := derivativeBound_pos hp
  have hcut : (cutoff p)^(edgePower p)=(exponent p-1)/(2*derivativeBound p) := by
    unfold cutoff
    rw [Real.rpow_inv_rpow (div_nonneg (sub_nonneg.mpr ha.le) (by positivity)) hβ.ne']
  apply (residualDerivative_bound hp hd).trans
  by_cases h : d≤cutoff p
  · have hpow := Real.rpow_le_rpow hd.le h hβ.le
    rw [hcut] at hpow
    have hmul := mul_le_mul_of_nonneg_left hpow hC.le
    have he : derivativeBound p*((exponent p-1)/(2*derivativeBound p))=(exponent p-1)/2 := by
      field_simp [hC.ne']
    rw [he] at hmul
    rw [Real.rpow_sub hd,Real.rpow_two,div_eq_mul_inv,inv_pow,← mul_assoc]
    exact (mul_le_mul_of_nonneg_right hmul (inv_nonneg.mpr (sq_nonneg d))).trans (le_add_of_nonneg_right (curvatureBound_pos hp ha).le)
  · have hh := Real.rpow_le_rpow_of_nonpos hc (le_of_not_ge h)
        (by linarith [(edgePower_pos hp).2.1] : edgePower p-2≤0)
    exact (mul_le_mul_of_nonneg_left hh hC.le).trans (le_add_of_nonneg_left
      (mul_nonneg (div_nonneg (sub_nonneg.mpr ha.le) (by norm_num)) (sq_nonneg _)))

/-- Strict score monotonicity on the feasible part of a compact
fractional-scale bracket. No relative clearance from the sample minimum
is required: the residual curvature is lower order even at contact. -/
theorem score_strictAnti {n : ℕ} {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (x : Fin n→ℝ) {δ : ℝ} (hδ : 0<δ) (j : Fin n) (hj : x j≤δ)
    (hC : (n:ℝ)*curvatureBound p < (exponent p-1)/2*(2*δ)⁻¹^2) :
    StrictAntiOn (fun t ↦ ∑ i,outwardScore p (x i+t))
      (Icc (-δ) δ ∩ {t | ∀ i,0<x i+t}) := by
  let K := Icc (-δ) δ ∩ {t : ℝ | ∀ i,0<x i+t}
  have hK : Convex ℝ K := by
    apply (convex_Icc _ _).inter
    have he : {t : ℝ | ∀ i,0<x i+t}=⋂ i : Fin n,Ioi (-x i) := by
      ext t
      simp only [mem_ofPred_eq,mem_iInter,mem_Ioi]
      constructor <;> intro h i <;> linarith [h i]
    rw [he]
    exact convex_iInter fun _ ↦ convex_Ioi _
  apply strictAntiOn_of_deriv_neg hK
  · intro t ht
    have hder := HasDerivAt.fun_sum (u:=(Finset.univ : Finset (Fin n)))
      (fun i _ ↦ (outwardScore_hasDeriv (p:=p) (ht.2 i)).comp t
        ((hasDerivAt_id t).const_add (x i)))
    exact hder.continuousAt.continuousWithinAt
  · intro t ht
    have ht' : t∈K := interior_subset ht
    have hder := HasDerivAt.fun_sum (u:=(Finset.univ : Finset (Fin n)))
      (fun i _ ↦ (outwardScore_hasDeriv (p:=p) (ht'.2 i)).comp t
        ((hasDerivAt_id t).const_add (x i)))
    have he : deriv (fun t ↦ ∑ i,outwardScore p (x i+t)) t =
        ∑ i, (-(exponent p-1)*(x i+t)⁻¹^2-residualDerivative p (x i+t)) := by
      simpa only [Function.comp_def,id_eq,mul_one,exponent] using hder.deriv
    rw [he]
    have hterm (i : Fin n) : -(exponent p-1)*(x i+t)⁻¹^2-residualDerivative p (x i+t) ≤
        -(exponent p-1)/2*(x i+t)⁻¹^2+curvatureBound p := by
      have h := (neg_le_abs _).trans (residualDerivative_split hp ha (ht'.2 i))
      linarith
    have hsum := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hterm i)
    simp only [Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul] at hsum
    have hjgap : x j+t≤2*δ := by linarith [ht'.1.2]
    have hinv : (2*δ)⁻¹≤(x j+t)⁻¹ := (inv_le_inv₀ (by positivity) (ht'.2 j)).mpr hjgap
    have hsq := pow_le_pow_left₀ (inv_nonneg.mpr (by positivity : 0≤2*δ)) hinv 2
    have hsum' : (x j+t)⁻¹^2≤∑ i,(x i+t)⁻¹^2 :=
      Finset.single_le_sum (f:=fun i : Fin n ↦ (x i+t)⁻¹^2) (fun _ _ ↦ sq_nonneg _) (Finset.mem_univ j)
    have h := mul_le_mul_of_nonneg_left (hsq.trans hsum') (show 0≤(exponent p-1)/2 by linarith)
    linarith

noncomputable def radius (p : V) (n k : ℕ) := ((k:ℝ)+1)/rate p n

def good {n : ℕ} (p : V) (k : ℕ) (x : Fin n→ℝ) : Prop :=
  0<radius p n k ∧ (∀ i,0<x i) ∧ (∃ j,x j≤radius p n k) ∧
    (n:ℝ)*curvatureBound p < (exponent p-1)/2*(2*radius p n k)⁻¹^2 ∧
    (∑ i,outwardScore p (x i+radius p n k))<0

theorem good_measurable {n : ℕ} (p : V) (k : ℕ) :
    MeasurableSet {x : Fin n→ℝ | good p k x} := by
  have h0 : MeasurableSet {x : Fin n→ℝ | 0<radius p n k} := by
    by_cases h : 0<radius p n k <;> simp [h]
  have h1 : MeasurableSet {x : Fin n→ℝ | ∀ i,0<x i} := by
    rw [show {x : Fin n→ℝ | ∀ i,0<x i}=⋂ i : Fin n,{x : Fin n→ℝ | 0<x i} by ext x; simp]
    exact MeasurableSet.iInter fun i ↦ measurableSet_lt measurable_const (measurable_pi_apply i)
  have h2 : MeasurableSet {x : Fin n→ℝ | ∃ j,x j≤radius p n k} := by
    rw [show {x : Fin n→ℝ | ∃ j,x j≤radius p n k}=
      ⋃ j : Fin n,{x : Fin n→ℝ | x j≤radius p n k} by ext x; simp]
    exact MeasurableSet.iUnion fun j ↦ measurableSet_le (measurable_pi_apply j) measurable_const
  have h3 : MeasurableSet {x : Fin n→ℝ | (n:ℝ)*curvatureBound p <
      (exponent p-1)/2*(2*radius p n k)⁻¹^2} := by
    by_cases h : (n:ℝ)*curvatureBound p < (exponent p-1)/2*(2*radius p n k)⁻¹^2 <;> simp [h]
  have hm : Measurable (outwardScore p) :=
    ((ParetoClanThreshold.score_continuous p).neg.measurable.comp measurable_log)
  have h4 : Measurable (fun x : Fin n→ℝ ↦ ∑ i,outwardScore p (x i+radius p n k)) := by fun_prop
  exact h0.inter (h1.inter (h2.inter (h3.inter (measurableSet_lt h4 measurable_const))))

theorem argmax_good {n : ℕ} {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (k : ℕ) (x : Fin n→ℝ) (hg : good p k x) {t : ℝ}
    (ht : t∈Icc (-(radius p n k)) (radius p n k))
    (hm : IsMaxOn (ParetoClanEdgeFit.likelihood p x) (Icc (-(radius p n k)) (radius p n k)) t) :
    t∈Ioo (-(radius p n k)) (radius p n k) ∧ (∀ i,0<x i+t) ∧
      IsLocalMax (localLogLikelihood p x) t ∧ (∑ i,outwardScore p (x i+t))=0 := by
  let δ := radius p n k
  have hδ : 0<δ := hg.1
  have hpos : 0<ParetoClanEdgeFit.likelihood p x 0 := Finset.prod_pos fun i _ ↦
    ParetoClanMoving.density_pos (by simpa using hg.2.1 i)
  have hpos' : 0<ParetoClanEdgeFit.likelihood p x t := hpos.trans_le (hm ⟨by linarith,by linarith⟩)
  have hf (i : Fin n) : 0<x i+t := by
    by_contra! h
    have he : ParetoClanMoving.density (-t) (p 3) (p 0) (p 1) (p 2) (x i)=0 := by
      rw [ParetoClanMoving.density,ite_eq_right (by linarith)]
    have hh : ParetoClanEdgeFit.likelihood p x t=0 :=
      Finset.prod_eq_zero (Finset.mem_univ i) he
    exact hpos'.ne' hh
  have ht₁ : -δ<t := by
    obtain ⟨j,hj⟩ := hg.2.2.1
    linarith [hf j]
  have ht₂ : t<δ := by
    by_contra! h
    have he : t=δ := le_antisymm ht.2 h
    subst t
    have hD := localLogLikelihood_deriv p x (v:=δ) (fun i ↦ by linarith [hg.2.1 i])
    have hs : (∑ i,outwardScore p (x i+δ))<0 := hg.2.2.2.2
    have hsl := (hasDerivAt_iff_tendsto_slope_left_right.mp hD).1.eventually (Iio_mem_nhds hs)
    have hleft : ∀ᶠ u in 𝓝[<] δ, 0<u := mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds hδ)
    have hright : ∀ᶠ u in 𝓝[<] δ, u<δ := self_mem_nhdsWithin
    obtain ⟨u,hu,hu₁,hu₂⟩ := (hsl.and (hleft.and hright)).exists
    have hgt : localLogLikelihood p x δ<localLogLikelihood p x u := by
      change slope (localLogLikelihood p x) δ u<0 at hu
      rw [slope_fun_def_field] at hu
      exact sub_pos.mp ((div_neg_iff.mp hu).resolve_right (fun h ↦ (sub_neg.mpr hu₂).not_gt h.2)).1
    have hh := exp_lt_exp.mpr hgt
    rw [ParetoClanEdgeFit.log_eq_likelihood p x (fun i ↦ by linarith [hg.2.1 i]),
      ParetoClanEdgeFit.log_eq_likelihood p x (fun i ↦ by linarith [hg.2.1 i])] at hh
    exact hh.not_ge (hm ⟨by linarith,hu₂.le⟩)
  let K := Icc (-δ) δ ∩ {u : ℝ | ∀ i,0<x i+u}
  have hK : K∈𝓝 t := by
    apply inter_mem (Icc_mem_nhds ht₁ ht₂)
    have he : {u : ℝ | ∀ i,0<x i+u}=⋂ i : Fin n,Ioi (-x i) := by
      ext u
      simp only [mem_ofPred_eq,mem_iInter,mem_Ioi]
      constructor <;> intro h i <;> linarith [h i]
    rw [he]
    exact (isOpen_iInter_of_finite fun _ ↦ isOpen_Ioi).mem_nhds (mem_iInter.mpr fun i ↦ by
      change -x i<t; linarith [hf i])
  have hmax : IsMaxOn (localLogLikelihood p x) K t := by
    intro u hu
    apply exp_le_exp.mp
    rw [ParetoClanEdgeFit.log_eq_likelihood p x hu.2,ParetoClanEdgeFit.log_eq_likelihood p x hf]
    exact hm hu.1
  have hlocal := hmax.isLocalMaxOn.isLocalMax hK
  exact ⟨⟨ht₁,ht₂⟩,hf,hlocal,hlocal.hasDerivAt_eq_zero (localLogLikelihood_deriv p x hf)⟩

theorem curvature_eventual {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (ha2 : exponent p<2) (k : ℕ) :
    ∀ᶠ n : ℕ in atTop, (n:ℝ)*curvatureBound p <
      (exponent p-1)/2*(2*radius p n k)⁻¹^2 := by
  have h := (NSBetaEdge.rate_negligible (edge_law hp) ha2).mul_const (curvatureBound p)
  rw [zero_mul] at h
  let M : ℝ := (k:ℝ)+1
  have hM : 0<M := by positivity
  have hη : 0<(exponent p-1)/(8*M^2) := div_pos (sub_pos.mpr ha) (by positivity)
  filter_upwards [h.eventually (Iio_mem_nhds hη),eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hr : 0<rate p n := Edge.scale_pos (edge_law hp) hn0
  have hn' : ((n:ℝ)/(rate p n)^2)*curvatureBound p < (exponent p-1)/(8*M^2) := hn
  have H := mul_lt_mul_of_pos_right hn' (sq_pos_of_pos hr)
  have he : (n:ℝ)/(rate p n)^2*curvatureBound p*(rate p n)^2=(n:ℝ)*curvatureBound p := by
    field_simp [hr.ne']
  have he' : (exponent p-1)/(8*M^2)*(rate p n)^2 =
      (exponent p-1)/2*(2*radius p n k)⁻¹^2 := by
    unfold radius
    change _ = (exponent p-1)/2*(2*(M/rate p n))⁻¹^2
    field_simp [hr.ne',hM.ne']
    ring
  rwa [he,he'] at H

theorem poisson_tail_small {a : ℝ} (ha : 1<a) (ha2 : a<2) :
    Tendsto (fun n : ℕ ↦ (Endpoint.poissonLaw a).real (Endpoint.poissonThresholdCrossing a (n:ℝ) 0))
      atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability a
  let Q := Endpoint.poissonLaw a
  let C (n : ℕ) := {w | (n:ℝ)<Endpoint.poissonRoot a w}
  have hC (n : ℕ) : MeasurableSet (C n) := measurableSet_lt measurable_const (Endpoint.measurable_poissonRoot a)
  have he : (⋂ n,C n)=∅ := by
    ext w
    simp only [mem_iInter,mem_empty_iff_false,iff_false]
    obtain ⟨n,hn⟩ := exists_nat_gt (Endpoint.poissonRoot a w)
    exact fun h ↦ hn.not_ge (h n).le
  have ht := tendsto_measure_iInter_atTop (μ:=Q)
    (fun n ↦ (hC n).nullMeasurableSet)
    (show Antitone C from fun n m hnm w hw ↦ (Nat.cast_le.mpr hnm : (n:ℝ)≤m).trans_lt hw)
    ⟨0,measure_ne_top _ _⟩
  rw [he,measure_empty] at ht
  have ht' := (ENNReal.continuousAt_toReal ENNReal.zero_ne_top).tendsto.comp ht
  simp only [ENNReal.toReal_zero] at ht'
  apply ht'.congr fun n ↦ ?_
  apply measureReal_congr
  filter_upwards [Endpoint.poisson_path_limit ha ha2] with w hw
  exact Endpoint.poisson_root_tail hw.2.2.1 hw.1 hw.2.1

theorem good_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p))
    (v η : ℝ) (hη : 0<η) :
    ∃ k : ℕ, |v|<(k:ℝ)+1 ∧ ∀ᶠ n : ℕ in atTop,
      P.real {w | ¬ good p k (fun i : Fin n ↦ sample.obs i w)}<η := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let a := exponent p
  let r := rate p
  have he := edge_law hp
  have hQ := poisson_tail_small ha ha2
  have hmin : Tendsto (fun j : ℕ ↦ exp (-((j:ℝ)^a))) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp ((tendsto_rpow_atTop he.exponent_pos).comp tendsto_natCast_atTop_atTop))
  obtain ⟨j,hj,hj₁,hj₂⟩ := ((eventually_gt_atTop (0:ℕ)).and
    ((hQ.eventually (Iio_mem_nhds (show 0<η/2 by positivity))).and
      (hmin.eventually (Iio_mem_nhds (show 0<η/2 by positivity))))).exists
  let M : ℝ := j
  have hM : 0<M := Nat.cast_pos.mpr hj
  obtain ⟨k,hk⟩ := exists_nat_gt (max M |v|)
  have hkM : M<(k:ℝ)+1 := by linarith [le_max_left M |v|]
  have hkv : |v|<(k:ℝ)+1 := by linarith [le_max_right M |v|]
  refine ⟨k,hkv,?_⟩
  have hcross := ParetoClanFractionalResidual.crossing_limit_all hp ha ha2 sample M
  have hmin' := ParetoClanEdge.minimum_survival he sample M hM
  have hcross' : (Endpoint.poissonLaw a).real (Endpoint.poissonThresholdCrossing a M 0)<η/2 := hj₁
  have hmin'' : exp (-M^a)<η/2 := hj₂
  have hpos : ∀ᵐ w ∂P,∀ i,0<sample.obs i w := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d))).mpr he.distance_pos
  filter_upwards [hcross.eventually (Iio_mem_nhds hcross'),hmin'.eventually (Iio_mem_nhds hmin''),
      curvature_eventual hp ha ha2 k,eventually_gt_atTop (0:ℕ)] with n hc hm hcurv hn
  have hr : 0<r n := Edge.scale_pos he hn
  let A := {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) M ∨ 0<localScore sample n M w}
  let B := {w | ∀ i<n,M/r n<sample.obs i w}
  have hsub : {w | ¬good p k (fun i : Fin n ↦ sample.obs i w)}≤ᵐ[P] A∪B := by
    filter_upwards [hpos] with w hw
    intro hbad
    by_contra h
    have hmin : ∃ j : Fin n,sample.obs j w≤M/r n := by
      by_contra! hh
      exact h (Or.inr fun i hi ↦ hh ⟨i,hi⟩)
    obtain ⟨i,hi⟩ := hmin
    let δ := radius p n k
    have hδ : 0<δ := div_pos (by positivity) hr
    have hδ' : M/r n<δ := div_lt_div_of_pos_right hkM hr
    have hanti := score_strictAnti hp ha (fun i : Fin n ↦ sample.obs i w) hδ i (hi.trans hδ'.le) hcurv
    have hV : M/r n∈Icc (-δ) δ ∩ {t : ℝ | ∀ i : Fin n,0<sample.obs i w+t} :=
      ⟨⟨by linarith [div_pos hM hr],hδ'.le⟩,fun i ↦ add_pos (hw i) (div_pos hM hr)⟩
    have hK : δ∈Icc (-δ) δ ∩ {t : ℝ | ∀ i : Fin n,0<sample.obs i w+t} :=
      ⟨⟨by linarith,le_rfl⟩,fun i ↦ add_pos (hw i) hδ⟩
    have hs : (∑ i : Fin n,outwardScore p (sample.obs i w+M/r n))≤0 := by
      have hh : localScore sample n M w≤0 := le_of_not_gt fun hh ↦ h (Or.inl (Or.inr hh))
      have hh' := (div_le_iff₀ hr).mp hh
      rw [zero_mul] at hh'
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (sample.obs i w+M/r n))]
      exact hh'
    have hneg := (hanti hV hK hδ').trans_le hs
    exact hbad ⟨hδ,fun i ↦ hw i,⟨i,hi.trans hδ'.le⟩,hcurv,hneg⟩
  have hA : P.real A<η/2 := hc
  have hB : P.real B<η/2 := hm
  exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans_lt
    ((measureReal_union_le _ _).trans_lt (by linarith))

theorem bracket_argmax {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n k : ℕ) :
    ∃ a : (Fin n→ℝ)→ℝ, Measurable a ∧ ∀ x,
      a x∈Icc (-(radius p n k)) (radius p n k) ∧
      IsMaxOn (ParetoClanEdgeFit.likelihood p x) (Icc (-(radius p n k)) (radius p n k)) (a x) := by
  have hδ : 0≤radius p n k := div_nonneg (by positivity) (Real.rpow_nonneg
    (mul_nonneg (edge_law hp).coefficient_pos.le (Nat.cast_nonneg _)) _)
  exact exists_measurable_argmax_on_compact isCompact_Icc
    (nonempty_Icc.mpr (by linarith)) (ParetoClanEdgeFit.likelihood_continuous hp ha)

noncomputable def bracketFit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n k : ℕ) :
    (Fin n→ℝ)→ℝ := (bracket_argmax hp ha n k).choose

theorem bracketFit_measurable {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n k : ℕ) :
    Measurable (bracketFit hp ha n k) := (bracket_argmax hp ha n k).choose_spec.1

theorem bracketFit_root {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n k : ℕ)
    (x : Fin n→ℝ) (hg : good p k x) :
    bracketFit hp ha n k x∈Ioo (-(radius p n k)) (radius p n k) ∧
      (∀ i,0<x i+bracketFit hp ha n k x) ∧
      IsLocalMax (localLogLikelihood p x) (bracketFit hp ha n k x) ∧
      (∑ i,outwardScore p (x i+bracketFit hp ha n k x))=0 :=
  argmax_good hp ha k x hg ((bracket_argmax hp ha n k).choose_spec.2 x).1
    ((bracket_argmax hp ha n k).choose_spec.2 x).2

noncomputable def fitData {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n : ℕ) :
    (Fin n→ℝ)→ℝ := SupportEdge.firstGood (good p) (bracketFit hp ha n)

theorem fitData_measurable {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n : ℕ) :
    Measurable (fitData hp ha n) :=
  SupportEdge.firstGood_measurable _ _ (good_measurable p) (bracketFit_measurable hp ha n)

theorem fitData_root {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    {n k : ℕ} (x : Fin n→ℝ) (hg : good p k x) :
    fitData hp ha n x∈Ioo (-(radius p n k)) (radius p n k) ∧
      (∀ i,0<x i+fitData hp ha n x) ∧
      IsLocalMax (localLogLikelihood p x) (fitData hp ha n x) ∧
      (∑ i,outwardScore p (x i+fitData hp ha n x))=0 := by
  obtain ⟨j,hjk,hgj,he⟩ := SupportEdge.firstGood_spec (good p) (bracketFit hp ha n) hg
  have h := bracketFit_root hp ha n j x hgj
  have hr : 0<rate p n := by
    by_contra! hbad
    have h := div_nonpos_of_nonneg_of_nonpos (show 0≤(k:ℝ)+1 by positivity) hbad
    exact hg.1.not_ge h
  have hδ : radius p n j≤radius p n k :=
    div_le_div_of_nonneg_right (by linarith [show (j:ℝ)≤k from Nat.cast_le.mpr hjk]) hr.le
  change fitData hp ha n x=bracketFit hp ha n j x at he
  rw [he]
  exact ⟨⟨(neg_le_neg hδ).trans_lt h.1.1,h.1.2.trans_le hδ⟩,h.2⟩

noncomputable def fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}
    (hp : p∈GB2.domain) (ha : 1<exponent p) (sample : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) :=
  fitData hp ha n (fun i : Fin n ↦ sample.obs i w)

theorem fit_aemeasurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}
    (hp : p∈GB2.domain) (ha : 1<exponent p) (sample : IIDSample P (distanceLaw p)) (n : ℕ) :
    AEMeasurable (fit hp ha sample n) P :=
  (fitData_measurable hp ha n).comp_aemeasurable
    (AEMeasurable.of_eval (fun i : Fin n ↦ (sample.law i).aemeasurable))

theorem fit_localMax_prob {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) :
    Tendsto (fun n : ℕ ↦ P.real {w | ¬ ((∀ i : Fin n,0<sample.obs i w+fit hp ha sample n w) ∧
      IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) (fit hp ha sample n w) ∧
      (∑ i : Fin n,outwardScore p (sample.obs i w+fit hp ha sample n w))=0)}) atTop (𝓝 0) := by
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le measureReal_nonneg,?_⟩
  intro η hη
  obtain ⟨k,hk,hG⟩ := good_probability hp ha ha2 sample 0 η hη
  filter_upwards [hG] with n hn
  apply (measureReal_mono ?_).trans_lt hn
  intro w hw hg
  exact hw (fitData_root hp ha (fun i : Fin n ↦ sample.obs i w) hg).2

theorem fit_tail_on_good {n k : ℕ} {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (x : Fin n→ℝ) (hg : good p k x) (v : ℝ) (hv : |v|<(k:ℝ)+1)
    (hr : 0<rate p n) :
    v<rate p n*fitData hp ha n x ↔
      (¬ ∀ i : Fin n,0<x i+v/rate p n) ∨ 0<(∑ i,outwardScore p (x i+v/rate p n)) := by
  let δ := radius p n k
  let r := rate p n
  obtain ⟨j,hj⟩ := hg.2.2.1
  have hanti := score_strictAnti hp ha x hg.1 j hj hg.2.2.2.1
  have H := fitData_root hp ha x hg
  have hf : fitData hp ha n x∈Icc (-δ) δ ∩ {t : ℝ | ∀ i,0<x i+t} :=
    ⟨⟨H.1.1.le,H.1.2.le⟩,H.2.1⟩
  have hv' : v/r∈Icc (-δ) δ := by
    refine ⟨?_,?_⟩
    · rw [show -δ=-((k:ℝ)+1)/r by unfold δ radius r; rw [neg_div]]
      exact div_le_div_of_nonneg_right (by linarith [neg_abs_le v]) hr.le
    · exact div_le_div_of_nonneg_right (by linarith [le_abs_self v]) hr.le
  rw [mul_comm (rate p n),← div_lt_iff₀ hr]
  by_cases hV : ∀ i : Fin n,0<x i+v/r
  · rw [iff_false_intro (not_not_intro hV),false_or]
    have hvf : v/r∈Icc (-δ) δ ∩ {t : ℝ | ∀ i,0<x i+t} := ⟨hv',hV⟩
    constructor
    · intro h
      simpa only [H.2.2.2] using hanti hvf hf h
    · intro h
      by_contra! hbad
      rcases hbad.eq_or_lt with he | hlt
      · rw [← he,H.2.2.2] at h
        exact lt_irrefl _ h
      · have hh := hanti hf hvf hlt
        linarith [H.2.2.2]
  · have hlt : v/r<fitData hp ha n x := by
      by_contra! hh
      exact hV (fun i ↦ (H.2.1 i).trans_le (by linarith))
    change v/r<fitData hp ha n x ↔ (¬ ∀ i : Fin n,0<x i+v/r) ∨ _
    exact iff_of_true hlt (Or.inl hV)

theorem fractional_fit_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) :
    let := Endpoint.poissonLaw_probability (exponent p)
    TendstoInDistribution (fun n w ↦ rate p n*fit hp ha sample n w)
      atTop (Endpoint.poissonRoot (exponent p)) (fun _ ↦ P) (Endpoint.poissonLaw (exponent p)) := by
  let a := exponent p
  let Q := Endpoint.poissonLaw a
  let := Endpoint.poissonLaw_probability a
  let L := Q.map (Endpoint.poissonRoot a)
  let hm := Endpoint.measurable_poissonRoot a
  let := (Measure.isProbabilityMeasure_map_iff hm.aemeasurable).mpr (inferInstance : IsProbabilityMeasure Q)
  have hlim : TendstoInDistribution (fun n w ↦ rate p n*fit hp ha sample n w)
      atTop id (fun _ ↦ P) L := by
    apply Threshold.distribution_of_tails (fun n ↦ (fit_aemeasurable hp ha sample n).const_mul _)
    intro v
    have hQ : L.real (Ioi v)=Q.real (Endpoint.poissonThresholdCrossing a v 0) := by
      rw [Measure.real,Measure.map_apply hm measurableSet_Ioi,← Measure.real]
      apply measureReal_congr
      filter_upwards [Endpoint.poisson_path_limit ha ha2] with w hw
      exact Endpoint.poisson_root_tail hw.2.2.1 hw.1 hw.2.1
    rw [hQ]
    let A (n : ℕ) := {w | v<rate p n*fit hp ha sample n w}
    let B (n : ℕ) := {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
        0<localScore sample n v w}
    have hB := ParetoClanFractionalResidual.crossing_limit_all hp ha ha2 sample v
    have hD : Tendsto (fun n ↦ P.real (A n)-P.real (B n)) atTop (𝓝 0) := by
      rw [Metric.tendsto_nhds]
      intro ε hε
      obtain ⟨k,hk,hG⟩ := good_probability hp ha ha2 sample v (ε/2) (by positivity)
      filter_upwards [hG,eventually_gt_atTop (0:ℕ)] with n hC hn
      have hr : 0<rate p n := Edge.scale_pos (edge_law hp) hn
      let C := {w | ¬good p k (fun i : Fin n ↦ sample.obs i w)}
      have he (w : Ω) (hg : good p k (fun i : Fin n ↦ sample.obs i w)) : w∈A n ↔ w∈B n := by
        rw [show w∈A n ↔ v<rate p n*fitData hp ha n (fun i : Fin n ↦ sample.obs i w) from Iff.rfl,
          fit_tail_on_good hp ha _ hg v hk hr]
        have he : (∀ i : Fin n,0<sample.obs i w+v/rate p n) ↔
            Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v := by
          unfold Edge.feasible
          constructor
          · intro h i hi
            have hh := mul_pos hr (h ⟨i,hi⟩)
            rw [mul_add,mul_div_cancel₀ _ hr.ne'] at hh
            exact hh
          · intro h i
            have hh := div_pos (h i i.isLt) hr
            rw [add_div,mul_div_cancel_left₀ _ hr.ne'] at hh
            exact hh
        rw [he]
        change (_ ∨ 0<∑ i : Fin n,outwardScore p (sample.obs i w+v/rate p n)) ↔
          (_ ∨ 0<localScore sample n v w)
        unfold localScore
        rw [div_pos_iff_of_pos_right hr,
          Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (sample.obs i w+v/rate p n))]
      have hsub₁ : A n⊆B n∪C := by
        intro w hw
        by_cases hg : good p k (fun i : Fin n ↦ sample.obs i w)
        · exact Or.inl ((he w hg).mp hw)
        · exact Or.inr hg
      have hsub₂ : B n⊆A n∪C := by
        intro w hw
        by_cases hg : good p k (fun i : Fin n ↦ sample.obs i w)
        · exact Or.inl ((he w hg).mpr hw)
        · exact Or.inr hg
      have h1 := (measureReal_mono (μ:=P) hsub₁).trans (measureReal_union_le _ _)
      have h2 := (measureReal_mono (μ:=P) hsub₂).trans (measureReal_union_le _ _)
      have hC' : P.real C<ε/2 := hC
      rw [Real.dist_eq,sub_zero,abs_lt]
      constructor <;> linarith
    have h := hD.add hB
    rw [zero_add] at h
    exact h.congr fun n ↦ by
      change P.real (A n)-P.real (B n)+P.real (B n)=_
      rw [sub_add_cancel]
      rfl
  exact ⟨hlim.forall_aemeasurable,hm.aemeasurable,by simpa only [Measure.map_id] using hlim.tendsto⟩

end Asymptotics.ParetoClanFractionalFit
