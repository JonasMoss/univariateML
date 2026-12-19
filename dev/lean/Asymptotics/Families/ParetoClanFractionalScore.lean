module

public import Asymptotics.Families.ParetoClanEdgeScore
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.Calculus.Deriv.Slope

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.ParetoClanFractionalScore
open ParetoClanEdgeScore
local notation "V" => GB2.Parameter

theorem residual_shift_ratio {p : V} (hp : p∈GB2.domain) {d u B : ℝ}
    (hd : 0<d) (hB : 1≤B) (hu : d/B≤d+u) :
    |distanceResidual p (d+u)-distanceResidual p d|≤
      derivativeBound p*B^(2-edgePower p)*d^(edgePower p-2)*|u| := by
  have hB' : 0<B := by linarith
  have hD (x : ℝ) (hx : x∈Ici (d/B)) : DifferentiableAt ℝ (distanceResidual p) x :=
    (distanceResidual_deriv p ((div_pos hd hB').trans_le hx)).differentiableAt
  have hbound (x : ℝ) (hx : x∈Ici (d/B)) :
      ‖deriv (distanceResidual p) x‖≤derivativeBound p*B^(2-edgePower p)*d^(edgePower p-2) := by
    have hx' : 0<x := (div_pos hd hB').trans_le hx
    rw [(distanceResidual_deriv p hx').deriv,Real.norm_eq_abs]
    apply (residualDerivative_bound hp hx').trans
    have hh : x^(edgePower p-2)≤(d/B)^(edgePower p-2) :=
      Real.rpow_le_rpow_of_nonpos (div_pos hd hB') hx (by linarith [(edgePower_pos hp).2.1])
    apply (mul_le_mul_of_nonneg_left hh (derivativeBound_pos hp).le).trans_eq
    rw [Real.div_rpow hd.le hB'.le,div_eq_mul_inv,← Real.rpow_neg hB'.le,neg_sub]
    ring
  have h := Convex.norm_image_sub_le_of_norm_deriv_le hD hbound (convex_Ici _) 
    (show d∈Ici (d/B) from div_le_self hd.le hB) (show d+u∈Ici (d/B) from hu)
  simpa only [Real.norm_eq_abs,add_sub_cancel_left] using h

theorem near_contact_bound {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν] {c a : ℝ}
    (he : Edge.EdgeLaw ν c a) (sample : IIDSample P ν) (v δ : ℝ) (_hδ : 0<δ) :
    ∀ᶠ n : ℕ in atTop, P.real {w | ∃ i : Fin n,
      0<Edge.scale c a n*sample.obs i w+v ∧
        Edge.scale c a n*sample.obs i w+v≤δ} ≤
      (n:ℝ)*ν.real (Ioc ((max 0 (-v))/Edge.scale c a n)
        ((max 0 (δ-v))/Edge.scale c a n)) := by
  let r := Edge.scale c a
  have hpos : ∀ᵐ w ∂P,∀ i,0<sample.obs i w := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0<x))).mpr he.distance_pos
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr := Edge.scale_pos he hn
  let A := Ioc ((max 0 (-v))/r n) ((max 0 (δ-v))/r n)
  have hsub : {w | ∃ i : Fin n,0<r n*sample.obs i w+v ∧ r n*sample.obs i w+v≤δ} ≤ᵐ[P]
      ⋃ i : Fin n,sample.obs i ⁻¹' A := by
    filter_upwards [hpos] with w hw
    rintro ⟨i,hi,hj⟩
    apply mem_iUnion.mpr
    refine ⟨i,?_⟩
    change max 0 (-v)/r n<sample.obs i w ∧ sample.obs i w≤max 0 (δ-v)/r n
    constructor
    · apply (div_lt_iff₀ hr).mpr
      rw [max_lt_iff]
      exact ⟨mul_pos (hw i) hr,by linarith⟩
    · apply (le_div_iff₀ hr).mpr
      exact (show sample.obs i w*r n≤δ-v by linarith).trans (le_max_right _ _)
  apply (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans
  have h := measure_iUnion_le (μ:=P) (fun i : Fin n ↦ sample.obs i ⁻¹' A)
  have heq (i : Fin n) : P (sample.obs i ⁻¹' A)=ν A := by
    rw [← Measure.map_apply_of_aemeasurable (sample.law i).aemeasurable measurableSet_Ioc,
      (sample.law i).map_eq]
  simp_rw [heq,tsum_fintype,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
  exact (ENNReal.toReal_mono (by simp [ENNReal.mul_ne_top,measure_ne_top]) h).trans_eq
    (by rw [ENNReal.toReal_mul,ENNReal.toReal_natCast,Measure.real])

theorem near_contact_limit_small {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν] {c a : ℝ}
    (he : Edge.EdgeLaw ν c a) (sample : IIDSample P ν) (v η : ℝ) (hη : 0<η) :
    ∃ δ>0, ∀ᶠ n : ℕ in atTop, P.real {w | ∃ i : Fin n,
      0<Edge.scale c a n*sample.obs i w+v ∧
      Edge.scale c a n*sample.obs i w+v≤δ}<η := by
  have hcont : ContinuousAt (fun δ : ℝ ↦ (max 0 (δ-v))^a-(max 0 (-v))^a) 0 := by
    apply ContinuousAt.sub _ continuousAt_const
    exact (continuous_const.max (continuous_id.sub continuous_const)).continuousAt.rpow_const
      (Or.inr he.exponent_pos.le)
  have hlim : Tendsto (fun δ : ℝ ↦ (max 0 (δ-v))^a-(max 0 (-v))^a) (𝓝[>] 0) (𝓝 0) := by
    simpa only [zero_sub,sub_self] using hcont.tendsto.mono_left (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
  have hpos : ∀ᶠ δ : ℝ in 𝓝[>] 0,0<δ := self_mem_nhdsWithin
  obtain ⟨δ,hδ,hsmall⟩ := (hpos.and
    (hlim.eventually (Iio_mem_nhds hη))).exists
  have hδ' : 0<δ := hδ
  refine ⟨δ,hδ',?_⟩
  have hl := Edge.scaled_box he (le_max_left 0 (-v))
    (max_le_max_left 0 (by linarith : -v≤δ-v))
  have hsmall' : (max 0 (δ-v))^a-(max 0 (-v))^a<η := hsmall
  filter_upwards [near_contact_bound he sample v δ hδ',hl.eventually (Iio_mem_nhds hsmall')] with n h1 h2
  exact h1.trans_lt h2

noncomputable def exponent (p : V) : ℝ := p 0*p 1
noncomputable def cdfCoefficient (p : V) : ℝ :=
  ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/exponent p

theorem edge_law {p : V} (hp : p∈GB2.domain) :
    Edge.EdgeLaw (distanceLaw p) (cdfCoefficient p) (exponent p) := by
  have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
  simpa only [distanceLaw,exponent,cdfCoefficient,mul_comm (p 1) (p 0)] using h

theorem edge_density {p : V} (hp : p∈GB2.domain) :
    Edge.EdgeDensity (distanceLaw p) (cdfCoefficient p) (exponent p)
      (ParetoClanMoving.density 0 (p 3) (p 0) (p 1) (p 2)) := by
  have h := ParetoClanEdge.edge_density (q:=p 2) hp.2.2.2 hp.1 hp.2.1
  simpa only [distanceLaw,exponent,cdfCoefficient,mul_comm (p 1) (p 0)] using h

noncomputable def rate (p : V) := Edge.scale (cdfCoefficient p) (exponent p)

theorem shifted_residual_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : exponent p<2)
    (hreg : 0<exponent p+edgePower p-2) (sample : IIDSample P (distanceLaw p)) (v ε : ℝ)
    (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|(∑ i ∈ Finset.range n,
        (distanceResidual p (sample.obs i w+v/rate p n)-distanceResidual p (sample.obs i w)))/rate p n|})
      atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let r := rate p
  have he := edge_law hp
  have hr := Edge.scale_tendsto he
  have hrate : Tendsto (fun n : ℕ ↦ (n:ℝ)/(r n)^2) atTop (𝓝 0) := NSBetaEdge.rate_negligible he ha
  let g (d : ℝ) := d^(edgePower p-2)
  have hg : Measurable g := by unfold g; fun_prop
  have hi : Integrable g (distanceLaw p) := derivative_majorant_integrable hp hreg
  rw [tendsto_order]
  constructor
  · intro l hl
    exact Eventually.of_forall fun _ ↦ hl.trans_le measureReal_nonneg
  · intro η hη
    obtain ⟨δ,hδ,hnear⟩ := near_contact_limit_small he sample v (η/2) (by positivity)
    let B := 1+|v|/δ
    have hB : 1≤B := by dsimp [B]; linarith [div_nonneg (abs_nonneg v) hδ.le]
    let C := derivativeBound p*B^(2-edgePower p)*|v|
    let A (n : ℕ) (w : Ω) := C*((n:ℝ)/(r n)^2)*empiricalMean sample g n w
    have hA : TendstoInMeasure P A atTop (fun _ ↦ 0) := by
      apply tendstoInMeasure_of_tendsto_ae
      · intro n
        have hm (i : ℕ) : AEMeasurable (fun w ↦ g (sample.obs i w)) P :=
          hg.comp_aemeasurable (sample.law i).aemeasurable
        exact (((Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm i)).const_mul _).const_mul _).aestronglyMeasurable
      · filter_upwards [sample.empiricalMean_tendsto_ae hg hi] with w hw
        have h := (hrate.const_mul C).mul hw
        simpa only [A,mul_zero,zero_mul] using h
    have hE := (tendstoInMeasure_iff_measureReal_norm.mp hA ε hε).eventually
      (Iio_mem_nhds (show 0<η/2 by positivity))
    have hpos : ∀ᵐ w ∂P,∀ i,0<sample.obs i w := ae_all_iff.mpr fun i ↦
      ((sample.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d))).mpr he.distance_pos
    filter_upwards [hnear,hE,eventually_gt_atTop (0:ℕ)] with n hnear' hE' hn
    have hr' : 0<r n := Edge.scale_pos he hn
    let E := {w | ε≤‖A n w-0‖}
    let F := {w | ∃ i : Fin n,0<r n*sample.obs i w+v ∧ r n*sample.obs i w+v≤δ}
    have hsub : {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧
        ε≤|(∑ i ∈ Finset.range n,
        (distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w)))/r n|}
        ≤ᵐ[P] E∪F := by
      filter_upwards [hpos] with w hw
      rintro ⟨hfeas,herr⟩
      by_contra hb
      have hg' (i : ℕ) (hi : i∈Finset.range n) : δ<r n*sample.obs i w+v :=
        lt_of_not_ge fun h ↦ hb (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,
          hfeas i (Finset.mem_range.mp hi),h⟩)
      have hratio (i : ℕ) (hi : i∈Finset.range n) :
          sample.obs i w/B≤sample.obs i w+v/r n := by
        have h' : δ/r n<sample.obs i w+v/r n := by
          apply (div_lt_iff₀ hr').mpr
          have hh := hg' i hi
          rwa [show (sample.obs i w+v/r n)*r n=r n*sample.obs i w+v by
            field_simp [hr'.ne']]
        have hB' : 0<B := by linarith
        apply (div_le_iff₀ hB').mpr
        unfold B
        have hmul := mul_le_mul_of_nonneg_left h'.le (div_nonneg (abs_nonneg v) hδ.le)
        have heq : |v|/δ*(δ/r n)=|v|/r n := by field_simp [hδ.ne']
        rw [heq] at hmul
        have hh : -v/r n≤|v|/r n := div_le_div_of_nonneg_right (show -v≤|v| by linarith [neg_abs_le v]) hr'.le
        rw [mul_add,mul_one,mul_comm (sample.obs i w+v/r n)]
        rw [neg_div] at hh
        linarith
      have hsum := (Finset.abs_sum_le_sum_abs (s:=Finset.range n)
        (fun i ↦ distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w))).trans
        (Finset.sum_le_sum (fun i hi ↦ residual_shift_ratio hp (hw i) hB (hratio i hi)))
      have hbound : |(∑ i ∈ Finset.range n,
          (distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w)))/r n|≤A n w := by
        rw [abs_div,abs_of_pos hr']
        apply (div_le_div_of_nonneg_right hsum hr'.le).trans_eq
        simp only [abs_div,abs_of_pos hr']
        have hsum' : (∑ i ∈ Finset.range n,derivativeBound p*B^(2-edgePower p)*
            (sample.obs i w)^(edgePower p-2)*(|v|/r n)) =
            (C/r n)*(∑ i ∈ Finset.range n,g (sample.obs i w)) := by
          rw [Finset.mul_sum]
          apply Finset.sum_congr rfl
          intro i hi
          dsimp [C,g]
          ring
        rw [hsum']
        unfold A empiricalMean
        simp only [smul_eq_mul]
        field_simp [hr'.ne',Nat.cast_ne_zero.mpr hn.ne']
      have h' : ‖A n w‖<ε := lt_of_not_ge fun h ↦ hb (Or.inl (by
        change ε≤‖A n w-0‖; simpa only [sub_zero] using h))
      have h'' : A n w<ε := (le_abs_self _).trans_lt (by simpa only [Real.norm_eq_abs] using h')
      linarith
    have hle := ENNReal.toReal_mono (measure_ne_top P (E∪F)) (measure_mono_ae hsub)
    exact hle.trans_lt ((measureReal_union_le E F).trans_lt (by
      have hE'' : P.real E<η/2 := hE'
      have hF'' : P.real F<η/2 := hnear'
      linarith))

noncomputable def localScore {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}
    (sample : IIDSample P (distanceLaw p)) (n : ℕ) (v : ℝ) (w : Ω) :=
  (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/rate p n))/rate p n

/-- The local score error is small once the centered residual sum, the
shifted residual increment and the residual mean identity are supplied. -/
theorem actualScore_error_of {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (sample : IIDSample P (distanceLaw p))
    (v ε : ℝ) (hε : 0<ε)
    (hR : TendstoInMeasure P (fun n w ↦ (∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w)-
      ∫ x,distanceResidual p x ∂distanceLaw p))/rate p n) atTop (fun _ ↦ 0))
    (hD : Tendsto (fun n : ℕ ↦ P.real {w | Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∧
      ε/2≤|(∑ i ∈ Finset.range n,
        (distanceResidual p (sample.obs i w+v/rate p n)-distanceResidual p (sample.obs i w)))/rate p n|})
      atTop (𝓝 0))
    (hmean : ∫ d,distanceResidual p d ∂distanceLaw p=(exponent p-1)*(∫ d,d⁻¹ ∂distanceLaw p)) :
    Tendsto (fun n : ℕ ↦ P.real {w | Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|localScore sample n v w-Edge.score (distanceLaw p) (exponent p) (rate p n) n
        (fun i ↦ sample.obs i w) v|}) atTop (𝓝 0) := by
  let a := exponent p
  let r := rate p
  have he := edge_law hp
  let R (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w)-
      ∫ x,distanceResidual p x ∂distanceLaw p))/r n
  let D (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,
      (distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w)))/r n
  replace hmean : ∫ d,distanceResidual p d ∂distanceLaw p=(a-1)*(∫ d,d⁻¹ ∂distanceLaw p) := hmean
  have hE := tendstoInMeasure_iff_measureReal_norm.mp hR (ε/2) (by positivity)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hD)
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hr : 0<r n := Edge.scale_pos he hn
    let E := {w | ε/2≤‖R n w-0‖}
    let F := {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧ ε/2≤|D n w|}
    have hsub : {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧
         ε≤|localScore sample n v w-Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|}
           ⊆E∪F := by
      intro w hw
      by_contra hb
      rcases hw with ⟨hfeas,herr⟩
      have hgap (i : ℕ) (hi : i ∈ Finset.range n) : 0<sample.obs i w+v/r n := by
        have hh := div_pos (hfeas i (Finset.mem_range.mp hi)) hr
        rw [add_div,mul_div_cancel_left₀ _ hr.ne'] at hh
        exact hh
      have hsum : (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n)) =
          ∑ i ∈ Finset.range n, ((a-1)*(sample.obs i w+v/r n)⁻¹-
            distanceResidual p (sample.obs i w+v/r n)) := by
        apply Finset.sum_congr rfl
        intro i hi
        exact outwardScore_decompose p (hgap i hi)
      have heq (i : ℕ) : (sample.obs i w+v/r n)⁻¹=r n*(r n*sample.obs i w+v)⁻¹ := by
        rw [show sample.obs i w+v/r n=(r n*sample.obs i w+v)/r n by field_simp [hr.ne'],
          inv_div,div_eq_mul_inv]
      have herror : localScore sample n v w-Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v =
          -(R n w+D n w) := by
        unfold localScore
        change (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n))/r n-
          Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v=_
        rw [hsum,Finset.sum_sub_distrib]
        simp_rw [heq,← mul_assoc,← Finset.mul_sum]
        unfold Edge.score R D
        rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,hmean]
        field_simp [hr.ne']
        ring
      rw [herror,abs_neg] at herr
      have hr' : |R n w|<ε/2 := lt_of_not_ge fun h ↦ hb (Or.inl (by
        change ε/2≤‖R n w-0‖
        simpa only [sub_zero,Real.norm_eq_abs] using h))
      have hd' : |D n w|<ε/2 := lt_of_not_ge fun h ↦ hb (Or.inr ⟨hfeas,h⟩)
      linarith [abs_add_le (R n w) (D n w)]
    exact (measureReal_mono hsub).trans (measureReal_union_le E F)


theorem actualScore_error {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (hreg : 0<exponent p+edgePower p-2) (sample : IIDSample P (distanceLaw p)) (v ε : ℝ)
    (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|localScore sample n v w-Edge.score (distanceLaw p) (exponent p) (rate p n) n
        (fun i ↦ sample.obs i w) v|}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  have hreg' : 0<p 0*p 1+2*p 0-2 := by
    change 0<p 0*p 1+edgePower p-2 at hreg
    linarith [(edgePower_pos hp).2.2,hp.1]
  exact actualScore_error_of hp sample v ε hε
    (SupportEdge.centered_l2_negligible sample ((residual_continuous p).measurable.comp measurable_log)
      (distanceResidual_memLp hp hreg') (NSBetaEdge.rate_negligible (edge_law hp) ha2))
    (shifted_residual_probability hp ha2 hreg sample v (ε/2) (by positivity)) (residual_mean hp ha hreg')

/-- The crossing probability of the local score converges to the
Poisson crossing probability once the score error is small at every
positive tolerance. -/
theorem crossing_limit_of {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) (v : ℝ)
    (herr : ∀ ε>0,Tendsto (fun n : ℕ ↦ P.real {w | Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|localScore sample n v w-Edge.score (distanceLaw p) (exponent p) (rate p n) n
        (fun i ↦ sample.obs i w) v|}) atTop (𝓝 0)) :
    Tendsto (fun n : ℕ ↦ P.real {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
      0<localScore sample n v w}) atTop
      (𝓝 ((Endpoint.poissonLaw (exponent p)).real (Endpoint.poissonThresholdCrossing (exponent p) v 0))) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let a := exponent p
  let Q := Endpoint.poissonLaw a
  let r := rate p
  let L := Q.real (Endpoint.poissonThresholdCrossing a v 0)
  let E (n : ℕ) (t : ℝ) := {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∨
      t<Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v}
  let A (n : ℕ) := {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∨ 0<localScore sample n v w}
  let B (n : ℕ) (ε : ℝ) := {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|localScore sample n v w-Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|}
  change Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 L)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/4
  have hδ : 0<δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have hie : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
  have hE : Tendsto e atTop (𝓝 0) := by
    have h := hie.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at h
    simpa [e,one_div] using h
  have hp' := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v hE
  have hm' := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v
    (show Tendsto (fun k ↦ -e k) atTop (𝓝 0) from by simpa using hE.neg)
  obtain ⟨k,hk₁,hk₂⟩ := ((hp'.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
    (hm'.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
  let ε := e k
  have hε : 0<ε := by dsimp [ε,e];positivity
  have hl : L-δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) := hk₁
  have hu : Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<L+δ := hk₂
  have hL := Edge.fractional_crossing (edge_law hp) (edge_density hp) ha ha2 sample v ε
  have hU := Edge.fractional_crossing (edge_law hp) (edge_density hp) ha ha2 sample v (-ε)
  have hB := herr ε hε
  filter_upwards [
    hL.eventually (Ioi_mem_nhds (show L-2*δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) by linarith)),
    hU.eventually (Iio_mem_nhds (show Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<L+2*δ by linarith)),
    hB.eventually (Iio_mem_nhds hδ)] with n hlo hhi hb
  have hsub₁ : E n ε⊆A n∪B n ε := by
    intro w hw
    rcases hw with h | h
    · exact Or.inl (Or.inl h)
    · by_cases hfeas : Edge.feasible (r n) n (fun i ↦ sample.obs i w) v
      · by_cases herr : ε≤|localScore sample n v w-
          Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|
        · exact Or.inr ⟨hfeas,herr⟩
        · exact Or.inl (Or.inr (by linarith [(abs_lt.mp (lt_of_not_ge herr)).1]))
      · exact Or.inl (Or.inl hfeas)
  have hsub₂ : A n⊆E n (-ε)∪B n ε := by
    intro w hw
    rcases hw with h | h
    · exact Or.inl (Or.inl h)
    · by_cases hfeas : Edge.feasible (r n) n (fun i ↦ sample.obs i w) v
      · by_cases herr : ε≤|localScore sample n v w-
          Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|
        · exact Or.inr ⟨hfeas,herr⟩
        · exact Or.inl (Or.inr (by linarith [(abs_lt.mp (lt_of_not_ge herr)).2]))
      · exact Or.inl (Or.inl hfeas)
  have hlo' : L-2*δ<P.real (E n ε) := hlo
  have hhi' : P.real (E n (-ε))<L+2*δ := hhi
  have hb' : P.real (B n ε)<δ := hb
  have h1 := (measureReal_mono (μ:=P) hsub₁).trans (measureReal_union_le _ _)
  have h2 := (measureReal_mono (μ:=P) hsub₂).trans (measureReal_union_le _ _)
  rw [Real.dist_eq,abs_lt]
  constructor <;> dsimp [δ] at * <;> linarith


theorem crossing_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (hreg : 0<exponent p+edgePower p-2) (sample : IIDSample P (distanceLaw p)) (v : ℝ) :
    Tendsto (fun n : ℕ ↦ P.real {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
      0<localScore sample n v w}) atTop
      (𝓝 ((Endpoint.poissonLaw (exponent p)).real (Endpoint.poissonThresholdCrossing (exponent p) v 0))) :=
  crossing_limit_of hp ha ha2 sample v fun ε hε ↦ actualScore_error hp ha ha2 hreg sample v ε hε

end Asymptotics.ParetoClanFractionalScore
