module
public import Asymptotics.Families.LeftGammaRace
public import PaperLib.Probability.FunctionalLimit.ContinuousMapping
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftGammaClosure
open LeftGammaRace Twopiece4GedProfilePath
open Twopiece4GedGlobalPoisson
open Twopiece4GedPathLaw (law Z)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {a : ℝ}

noncomputable def scaledEndpoint {n : ℕ} (hn : 0<n) (a : ℝ) (d : Fin n→ℝ) (q : ℝ×ℝ) :=
  -first hn (rawMarks a d)+q.2*log (normalizedSum hn (rawMarks a d) q.2/(q.1/a*q.2))

/-- Exact profiled physical log endpoint, not the nominal Prentice μ. -/
theorem scaledEndpoint_finite {n : ℕ} (hn : 0<n) (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain) (he : 0<q.2) :
    scaledEndpoint hn a d q=(n:ℝ)*a*
      GenGammaFreePowerRate.physicalEndpoint (finiteParam hn a d q) := by
  let k := q.1/a*q.2/(n:ℝ)
  let b := (n:ℝ)*a/q.2
  let v := GammaPowerLayer.profileEndpoint (fun i ↦ -d i) (contact hn a d) b k
  have hA : 0<q.1 := hq.1
  have hk : 0<k := by dsimp [k]; positivity
  have hp : sqrt k≠0 := (sqrt_pos.mpr hk).ne'
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  have hP : GenGammaFreePowerRate.physicalEndpoint (finiteParam hn a d q)=v := by
    change v+k/q.1*log k-(sqrt k/q.1)/(1/sqrt k)*log (1/(1/sqrt k)^2)=v
    rw [div_pow,sq_sqrt hk.le,one_pow,one_div_div,div_one,div_div_eq_mul_div]
    have hs : sqrt k/q.1/(1/sqrt k)=k/q.1 := by
      field_simp [hA.ne',hp]
      exact sq_sqrt hk.le
    -- simplify the product form directly
    field_simp [hA.ne',hp]
    ring_nf
    rw [sq_sqrt hk.le]
    ring
  rw [hP]
  unfold scaledEndpoint v GammaPowerLayer.profileEndpoint
  rw [profile_layerSum hn ha d he]
  have hnk : (n:ℝ)*k=q.1/a*q.2 := by dsimp [k]; field_simp
  rw [hnk]
  unfold contact b
  field_simp [ha.ne',hnR,he.ne']

theorem scaledEndpoint_zero {n : ℕ} (hn : 0<n) (ha : 0<a) (d : Fin n→ℝ) (A : ℝ) :
    scaledEndpoint hn a d (A,0)=(n:ℝ)*a*contact hn a d := by
  unfold scaledEndpoint contact
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  simp only [mul_zero,zero_mul,add_zero]
  field_simp [hnR,ha.ne']

theorem endpoint_relation {n : ℕ} (hn : 0<n) (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain) :
    q.1/a*scaledEndpoint hn a d q=
      gammaTerm n (q.1/a*q.2)-q.1/a*q.2-localCriterion hn (rawMarks a d) (q.1/a) q.2 := by
  have hA : 0<q.1 := hq.1
  rcases lt_or_eq_of_le hq.2 with he|he
  · have hs : 0<normalizedSum hn (rawMarks a d) q.2 :=
      zero_lt_one.trans_le (normalizedSum_bounds hn _ he.le).1
    unfold scaledEndpoint localCriterion
    rw [log_div hs.ne' (mul_pos (div_pos hA ha) he).ne']
    ring
  · have h : q.2=0 := he.symm
    simp [scaledEndpoint,localCriterion,h,gammaTerm,Gamma_one]

noncomputable def endpointEstimate (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) : ℝ :=
  if hn : 0<n then scaledEndpoint hn a (fun i : Fin n ↦ s.obs i w) (m.estimate n w) else 0

theorem endpointEstimate_measurable (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) : AEMeasurable (endpointEstimate s m n) P := by
  by_cases hn : 0<n
  · rw [show endpointEstimate s m n=fun w ↦ scaledEndpoint hn a (fun i : Fin n ↦ s.obs i w) (m.estimate n w) by
      funext w; simp [endpointEstimate,hn]]
    have hm : AEMeasurable (marks s n) P := marks_measurable s n
    have hc : AEMeasurable (fun w ↦ (m.estimate n w).1/a) P :=
      ((m.measurable_estimate n).fst.div_const _).aemeasurable
    have he : AEMeasurable (fun w ↦ (m.estimate n w).2) P :=
      (m.measurable_estimate n).snd.aemeasurable
    have hF : AEMeasurable (fun w ↦ first hn (marks s n w)) P :=
      (first_continuous hn).measurable.comp_aemeasurable hm
    have hS : AEMeasurable (fun w ↦ normalizedSum hn (marks s n w) (m.estimate n w).2) P := by
      unfold normalizedSum
      exact Finset.aemeasurable_fun_sum _ fun i _ ↦
        ((hF.sub ((measurable_pi_apply i).comp_aemeasurable hm)).div he).exp
    exact hF.neg.add (he.mul (hS.div (hc.mul he)).log)
  · rw [show endpointEstimate s m n=fun _ ↦ 0 by funext w; simp [endpointEstimate,hn]]
    exact aemeasurable_const

noncomputable def gammaError (n : ℕ) (r : ℝ) := gammaTerm n r-r*eulerMascheroniConstant

theorem gammaError_measurable (n : ℕ) : Measurable (gammaError n) := by
  unfold gammaError gammaTerm
  exact (measurable_const.mul (Real.measurable_log.comp (Real.measurable_Gamma.comp (by fun_prop)))).sub
    (measurable_id.mul_const _)

theorem gammaError_uniform {R : ℝ} (hR : 0<R) {e : ℝ} (he : 0<e) :
    ∀ᶠ n : ℕ in atTop,∀ r∈Icc (0:ℝ) R,|gammaError n r|<e := by
  filter_upwards [LeftGammaProfile.uniform_normalizer hR he] with n hn r hr
  have H := hn r hr 1
  convert H using 1
  unfold gammaError gammaTerm LeftGammaProfile.gain LeftGammaProfile.limitGain GammaPowerLayer.normalizer
  ring_nf

omit [IsProbabilityMeasure P] in
theorem gammaError_vanishes (ha : 0<a) {m : EstimatorSequence Ω (ℝ×ℝ)}
    (hr : TendstoInMeasure P (fun n w ↦ (m.estimate n w).1/a) atTop (fun _ ↦ 1))
    (ht : BoundedInProbability P (fun n w ↦ (m.estimate n w).2))
    (hm : Tendsto (fun n ↦ P {w | m.estimate n w∉profileDomain}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ gammaError n ((m.estimate n w).1/a*(m.estimate n w).2))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro e he
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun n ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by norm_num⟩
  obtain ⟨R,hR,hb⟩ := ht (η/3) hη3
  let U := 2*max R 1
  have hU : 0<U := by dsimp [U]; positivity
  have hc := (tendstoInMeasure_iff_norm.mp hr) (1/2) (by norm_num)
  filter_upwards [gammaError_uniform hU he,hb,
    hc.eventually (Iio_mem_nhds hη3),hm.eventually (Iio_mem_nhds hη3)] with n hN hW hC hF
  let A := {w | R<‖(m.estimate n w).2‖}
  let B := {w | (1/2:ℝ)≤‖(m.estimate n w).1/a-1‖}
  let F := {w | m.estimate n w∉profileDomain}
  have hsub : {w | e≤‖gammaError n ((m.estimate n w).1/a*(m.estimate n w).2)-0‖}⊆A∪B∪F := by
    intro w hw
    by_contra! h
    have hq : m.estimate n w∈profileDomain := not_not.mp (fun h' ↦ h (Or.inr h'))
    have hp : 0<(m.estimate n w).1/a := div_pos hq.1 ha
    have hwidth : (m.estimate n w).2≤R := by
      have hh : ‖(m.estimate n w).2‖≤R := le_of_not_gt fun hh ↦ h (Or.inl (Or.inl hh))
      simpa [Real.norm_eq_abs,abs_of_nonneg hq.2] using hh
    have hc : (m.estimate n w).1/a≤2 := by
      have hh : ‖(m.estimate n w).1/a-1‖<1/2 := lt_of_not_ge fun hh ↦ h (Or.inl (Or.inr hh))
      rw [Real.norm_eq_abs] at hh
      linarith [(abs_lt.mp hh).2]
    have hR' : (m.estimate n w).1/a*(m.estimate n w).2∈Icc 0 U := by
      refine ⟨mul_nonneg hp.le hq.2,?_⟩
      exact (mul_le_mul hc hwidth hq.2 (by norm_num)).trans
        (mul_le_mul_of_nonneg_left (le_max_left _ _) (by norm_num))
    have H := hN _ hR'
    have H' : e≤|gammaError n ((m.estimate n w).1/a*(m.estimate n w).2)| := by
      simpa [Real.norm_eq_abs] using hw
    linarith
  calc
    _≤P (A∪B∪F) := measure_mono hsub
    _≤P A+P B+P F := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _<η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hW hC) hF
    _=η := by
      rw [← ENNReal.add_div,← ENNReal.add_div, ← two_mul, ← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]

#print axioms scaledEndpoint_finite
#print axioms endpoint_relation
#print axioms gammaError_vanishes

/-- Joint limiting physical width and scaled endpoint of the closed
profile. Includes the sharp branch, not just finite fits. -/
theorem endpoint_width_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ ((m.estimate n w).2,endpointEstimate s m n w))
      atTop globalTuple (fun _ ↦ P) law := by
  let c (n : ℕ) (w : Ω) := (m.estimate n w).1/a
  let g (n : ℕ) (w : Ω) := gammaError n (c n w*(m.estimate n w).2)
  have hc (n : ℕ) : AEMeasurable (c n) P := ((m.measurable_estimate n).fst.div_const _).aemeasurable
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (gammaError_measurable n).comp_aemeasurable ((hc n).mul (m.measurable_estimate n).snd.aemeasurable)
  have h := fittedTuple_limit ha s m hm
  have h1 := h.prodMk_of_tendstoInMeasure_const _ _ _ (ratio_consistent ha s m hm) hc
  have h2 := h1.prodMk_of_tendstoInMeasure_const _ _ _ (gammaError_vanishes ha (ratio_consistent ha s m hm)
    (width_tight ha s m hm) (domain_of_fit hm)) hg
  let f (z : ((ℝ×ℝ)×ℝ)×ℝ) :=
    (z.1.1.1,(z.1.1.2+z.2+(z.1.2-1)*z.1.1.1*(eulerMascheroniConstant-1))/z.1.2)
  have hf : Measurable f := by unfold f; fun_prop
  have hcont : ∀ᵐ z ∂law, ContinuousAt f ((globalTuple z,1),0) := by
    apply ae_of_all
    intro z
    unfold f
    fun_prop (disch := norm_num)
  have h3 := h2.comp_of_ae_continuousAt_eval hf hcont
  have h4 : TendstoInDistribution (fun n w ↦ f ((fittedTuple s m n w,c n w),g n w))
      atTop globalTuple (fun _ ↦ P) law := by
    apply h3.congr (fun n ↦ ae_of_all _ fun _ ↦ rfl)
    exact ae_of_all _ fun z ↦ by simp [f]
  apply limit_of_sub_tendstoInMeasure h4
  · intro n
    exact (m.measurable_estimate n).snd.aemeasurable.prodMk (endpointEstimate_measurable s m n)
  · rw [tendstoInMeasure_iff_norm]
    intro e he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw hf'
    have hq := (hf' hn).1
    let q := m.estimate n w
    have hA : 0<q.1 := hq.1
    have hcc : 0<c n w := div_pos hA ha
    have H := endpoint_relation hn ha (fun i : Fin n ↦ s.obs i w) hq
    have heq : f ((fittedTuple s m n w,c n w),g n w)=(q.2,endpointEstimate s m n w) := by
      simp only [f,fittedTuple,hn,dite_eq_left,endpointEstimate,c,g,gammaError]
      refine Prod.ext ?_ ?_
      · rfl
      · apply (div_eq_iff hcc.ne').mpr
        change (eulerMascheroniConstant-1)*q.2-localCriterion hn (marks s n w) (q.1/a) q.2+
          (gammaTerm n (q.1/a*q.2)-q.1/a*q.2*eulerMascheroniConstant)+
          (q.1/a-1)*q.2*(eulerMascheroniConstant-1)=_ 
        change q.1/a*scaledEndpoint hn a (fun i : Fin n ↦ s.obs i w) q=_
          at H
        change q.1/a*scaledEndpoint hn a (fun i : Fin n ↦ s.obs i w) q=gammaTerm n (q.1/a*q.2)-q.1/a*q.2-localCriterion hn (marks s n w) (q.1/a) q.2 at H
        linear_combination -H
    change e≤‖(q.2,endpointEstimate s m n w)-f ((fittedTuple s m n w,c n w),g n w)-0‖ at hw
    rw [heq,sub_self,sub_zero,norm_zero] at hw
    linarith

#print axioms endpoint_width_limit

/-- The bulk score holds for either selected closure branch. -/
theorem closed_rate_score {n : ℕ} (hn : 0<n) (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain)
    (hf : IsMaxOn (profiled hn a d) profileDomain q) :
    q.1⁻¹=(∑ i,d i)/(n:ℝ)+scaledEndpoint hn a d q/((n:ℝ)*a)+
      q.2/((n:ℝ)*a)*deriv (log ∘ Gamma) (1+q.1/a*q.2/(n:ℝ)) := by
  have hA : 0<q.1 := hq.1
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  rcases lt_or_eq_of_le hq.2 with he|he
  · let p := finiteParam hn a d q
    have hp := finiteParam_domain hn ha d hq he
    have hfit := fit_finite_max hn ha d hq he hf
    have H := GenGammaFreePowerBulk.rate_score hn (fun i ↦ -d i) hp.1 hp.2
      (D:={p∈GenGamma.domain | 0<p 2}) (fun x hx hQ ↦ ⟨hx,hQ⟩) hfit
    dsimp only at H
    have hc := finiteParam_coordinates hn ha d hq he
    dsimp only at hc
    rw [hc.1,hc.2] at H
    have hW : q.1/a*q.2/(n:ℝ)/q.1=q.2/((n:ℝ)*a) := by
      field_simp [hA.ne',ha.ne',hnR]
    rw [hW,Finset.sum_neg_distrib] at H
    have hE := scaledEndpoint_finite hn ha d hq he
    have hv : scaledEndpoint hn a d q/((n:ℝ)*a)=
        GenGammaFreePowerRate.physicalEndpoint p := by
      rw [hE]; field_simp <;> rfl
    rw [hv]
    have hphysical : GenGammaFreePowerRate.physicalEndpoint p=
        p 0-q.2/((n:ℝ)*a)*log (q.1/a*q.2/(n:ℝ)) := by
      unfold GenGammaFreePowerRate.physicalEndpoint
      rw [hc.2]
      have hW' : p 1/p 2=q.2/((n:ℝ)*a) := by
        let k := q.1/a*q.2/(n:ℝ)
        have hk : 0<k := by dsimp [k]; positivity
        change sqrt k/q.1/(1/sqrt k)=_
        have heq : sqrt k/q.1/(1/sqrt k)=k/q.1 := by
          field_simp [(sqrt_pos.mpr hk).ne',hA.ne']
          exact sq_sqrt hk.le
        rw [heq]
        exact hW
      rw [hW']
    rw [hphysical]
    change q.1⁻¹=p 0-q.2/((n:ℝ)*a)*log (q.1/a*q.2/(n:ℝ))-(-∑ i,d i)/(n:ℝ)+q.2/((n:ℝ)*a)*deriv (log ∘ Gamma) (1+q.1/a*q.2/(n:ℝ)) at H
    rw [neg_div,sub_neg_eq_add] at H
    linear_combination H
  · have h : q=(q.1,0) := Prod.ext rfl he.symm
    rw [h]
    simp only [Prod.fst,Prod.snd,zero_div,zero_mul,add_zero]
    rw [scaledEndpoint_zero hn ha]
    have hC : (n:ℝ)*a*contact hn a d/((n:ℝ)*a)=contact hn a d := by field_simp
    rw [hC]
    exact sharp_rate_eq hn ha d hA (h ▸ hf)

theorem bulk_inverse_tight (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n w ↦ (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)) := by
  obtain ⟨C,hC,hD⟩ := GenGammaFreePowerBulk.logGamma_deriv_bound
  obtain ⟨G,hG,hb⟩ := positive_collar ha s (e:=1) (r:=1) one_pos one_pos
  have hT := boundedInProbability_of_limit (endpoint_width_limit ha s m hm)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,ht⟩ := hT (η/2) hη2
  let F (n : ℕ) := G n∩{w | fitEvent s m n w}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter hG
      (show Tendsto (fun n ↦ P {w | fitEvent s m n w}ᶜ) atTop (𝓝 0) from hm)
  refine ⟨(1+C)*R/a,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),ht,hF.eventually (Iio_mem_nhds hη2)] with n hn htail hFn
  let S := {w | R<‖((m.estimate n w).2,endpointEstimate s m n w)‖}
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  have hsub : {w | (1+C)*R/a<‖(n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)‖}⊆S∪(F n)ᶜ := by
    intro w hw
    by_contra! hh
    have hF' : w∈F n := by by_contra h; exact hh (Or.inr h)
    have hq := (hF'.2 hn).1
    have hf := (hF'.2 hn).2
    let q := m.estimate n w
    have hA : 0<q.1 := hq.1
    have he : 0≤q.2 := hq.2
    have hR' : ‖(q.2,endpointEstimate s m n w)‖≤R := le_of_not_gt fun h ↦ hh (Or.inl h)
    have hwidth : |q.2|≤R := (norm_fst_le _).trans hR'
    have hEnd : |endpointEstimate s m n w|≤R := (norm_snd_le _).trans hR'
    have hr : 0≤q.1/a*q.2/(n:ℝ) := by positivity
    have hr1 : q.1/a*q.2/(n:ℝ)≤1 := by
      rcases lt_or_eq_of_le he with h|h
      · exact (hb n w hn hF'.1 q hq h hf).2
      · rw [← h]; simp
    have hdig := hD _ hr hr1
    have H := closed_rate_score hn ha (fun i : Fin n ↦ s.obs i w) hq hf
    have hmean : (∑ i : Fin n,s.obs i w)/(n:ℝ)=empiricalMean s id n w := by
      rw [Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ s.obs i w)]
      simp [empiricalMean,div_eq_mul_inv,mul_comm]
    rw [hmean,show scaledEndpoint hn a (fun i : Fin n ↦ s.obs i w) q=endpointEstimate s m n w by
      simp [endpointEstimate,hn,q]] at H
    have heq : (n:ℝ)*(q.1⁻¹-empiricalMean s id n w)=
        endpointEstimate s m n w/a+q.2/a*deriv (log ∘ Gamma) (1+q.1/a*q.2/(n:ℝ)) := by
      rw [H]
      field_simp [ha.ne',hnR]
      ring
    change (1+C)*R/a<‖(n:ℝ)*(q.1⁻¹-empiricalMean s id n w)‖ at hw
    rw [heq,Real.norm_eq_abs] at hw
    have H' := abs_add_le (endpointEstimate s m n w/a)
      (q.2/a*deriv (log ∘ Gamma) (1+q.1/a*q.2/(n:ℝ)))
    rw [abs_mul,abs_div,abs_div,abs_of_pos ha] at H'
    have h1 := mul_le_mul (div_le_div_of_nonneg_right hwidth ha.le) hdig (abs_nonneg _) (div_nonneg hR ha.le)
    have h2 := div_le_div_of_nonneg_right hEnd ha.le
    have h3 : R/a*C+R/a=(1+C)*R/a := by ring
    linarith
  calc
    _≤P (S∪(F n)ᶜ) := measure_mono hsub
    _≤P S+P (F n)ᶜ := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add htail hFn
    _=η := ENNReal.add_halves _

#print axioms closed_rate_score
#print axioms bulk_inverse_tight

theorem bulk_inverse_negligible (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n : ℕ ↦ fun w ↦ sqrt (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w))
      atTop (fun _ ↦ 0) := by
  have hb := bulk_inverse_tight ha s m hm
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := hb η hη
  have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hsqrt.eventually (eventually_gt_atTop (R/ε))]
    with n hRn hn hlarge
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  apply (measure_mono ?_).trans_lt hRn
  intro w hw
  let A := (m.estimate n w).1⁻¹-empiricalMean s id n w
  change ε≤‖sqrt (n:ℝ)*A-0‖ at hw
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos hs] at hw
  change R<‖(n:ℝ)*A‖
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos hnR]
  have hlarge' := (div_lt_iff₀ hε).mp (show R/ε<sqrt (n:ℝ) from hlarge)
  have H := mul_le_mul_of_nonneg_left hw hs.le
  rw [← mul_assoc,show sqrt (n:ℝ)*sqrt (n:ℝ)=(n:ℝ) by rw [← sq,sq_sqrt hnR.le]] at H
  linarith only [hlarge',H]

theorem bulk_inverse_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ (m.estimate n w).1⁻¹) a⁻¹)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((a^2)⁻¹:ℝ).toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (Threshold.exponential_mean_limit ha s)
  · intro n
    exact (((m.measurable_estimate n).fst.inv.sub_const (a⁻¹)).const_mul _).aemeasurable
  apply (bulk_inverse_negligible ha s m hm).congr
  · intro n
    exact ae_of_all _ fun w ↦ by simp [rootNError,smul_eq_mul]; ring
  · exact ae_of_all _ fun _ ↦ rfl

theorem bulk_rate_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ (m.estimate n w).1) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  let μ := gaussianReal 0 ((a^2)⁻¹:ℝ).toNNReal
  let Q := gaussianReal 0 (a^2).toNNReal
  let e : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1⁻¹,fun n ↦ (m.measurable_estimate n).fst.inv⟩
  have h := bulk_inverse_limit ha s m hm
  have hd := Reparam.delta_method ((hasDerivAt_id a⁻¹).inv (inv_ne_zero ha.ne')).hasFDerivAt
    measurable_inv (m:=e) h
  have he (x : ℝ) : (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) x = -(a ^ 2) * x := by
    simp [ContinuousLinearMap.smulRight_apply, inv_pow, div_eq_mul_inv, mul_comm]
  have hz : HasLaw (fun x : ℝ ↦ -(a ^ 2) * x) Q μ := by
    refine ⟨by fun_prop,?_⟩
    dsimp [μ,Q]
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    have hpos : 0≤(a^2)⁻¹ := by positivity
    simp [Real.toNNReal_of_nonneg,hpos,sq_nonneg]
    field_simp
  have hmap : μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1:ℝ→L[ℝ]ℝ)
      (-(1:ℝ)/(a⁻¹)^2)) (id x))=Q := by simp only [id_eq,he]; exact hz.map_eq
  refine ⟨fun n ↦ (((m.measurable_estimate n).fst.sub_const a).const_mul _).aemeasurable,
    measurable_id.aemeasurable,?_⟩
  have H := hd.tendsto
  have htarget : (⟨μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1:ℝ→L[ℝ]ℝ)
      (-(1:ℝ)/(a⁻¹)^2)) (id x)),inferInstance⟩ : ProbabilityMeasure ℝ)=⟨Q.map id,inferInstance⟩ :=
    Subtype.ext (hmap.trans Measure.map_id.symm)
  change Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ e.estimate n) (a⁻¹)⁻¹ n),
    inferInstance⟩ : ProbabilityMeasure ℝ)) atTop (@nhds (ProbabilityMeasure ℝ) _ (⟨μ.map (fun x ↦
     (ContinuousLinearMap.smulRight (1:ℝ→L[ℝ]ℝ) (-(1:ℝ)/(a⁻¹)^2)) (id x)),inferInstance⟩)) at H
  rw [htarget] at H
  apply H.congr
  intro n
  apply Subtype.ext
  apply Measure.map_congr
  exact ae_of_all _ fun w ↦ by simp [e,rootNError]

#print axioms bulk_rate_limit

/-- The closed positive-sign profile is the actual all-free supremum
with probability tending to one. Exclusion of the wrong sign and
the normal seam uses the prior full-domain confinement theorem. -/
theorem global_finite_comparison (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w (hn : 0<n),w∈G n → ∀ q∈profileDomain,
        IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i w)) profileDomain q →
        ∀ p∈GenGamma.domain,
          (∑ i : Fin n,GenGamma.logDensity (-s.obs i w) p)≤
            profiled hn a (fun i : Fin n ↦ s.obs i w) q := by
  obtain ⟨G,hG,hb⟩ := GenGammaFreePowerConfine.free_competitors_near ha s 1 1 one_pos one_pos
  obtain ⟨H,hH,ho⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  refine ⟨fun n ↦ G n∩H n,GenGammaFreePowerConfine.failure_inter hG hH,?_⟩
  intro n w hn hw q hq hf p hp
  by_cases hQ : 0<p 2
  · have H := profile_dominates hn ha (fun i : Fin n ↦ s.obs i w) hp hQ
    exact H.2.trans (hf H.1)
  · by_contra! h
    have htrue := profiled_competitive hn ha (fun i : Fin n ↦ s.obs i w)
      (fun i ↦ (ho n w hw.2).1 i |>.le) hf
    exact hQ ((zero_lt_one.trans (hb n w hn hw.1 p hp (htrue.trans h.le)).1))

/-- Width zero is an actual limit of the finite likelihood, even
at the sample contact. Positive width is represented exactly. -/
theorem profile_is_supremum {n : ℕ} (hn : 0<n) (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain)
    (hup : ∀ p∈GenGamma.domain,(∑ i,GenGamma.logDensity (-d i) p)≤profiled hn a d q) :
    IsLUB ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (-d i) p) '' GenGamma.domain)
      (profiled hn a d q) := by
  refine ⟨?_,?_⟩
  · rintro z ⟨p,hp,rfl⟩; exact hup p hp
  intro z hz
  rcases lt_or_eq_of_le hq.2 with he|he
  · rw [profiled_finite hn ha d hq he]
    exact hz ⟨_,(finiteParam_domain hn ha d hq he).1,rfl⟩
  · have hA : 0<q.1 := hq.1
    have heq : q=(q.1,0) := Prod.ext rfl he.symm
    rw [heq,profile_sharp hn ha]
    let M := contact hn a d
    let p (k : ℝ) := GenGammaHeldLayerLimit.signedPar M 1 (GenGammaHeldLayerLimit.par k q.1)
    have hlim (i : Fin n) : Tendsto (fun k : ℝ ↦ GenGamma.logDensity (-d i) (p k))
      (𝓝[>] 0) (𝓝 (log q.1+q.1*(-d i-M))) := by
      have H := GenGammaHeldLayerLimit.sharp_path hA (sub_nonneg.mpr (contact_upper hn ha d i))
      refine (show Tendsto _ _ (𝓝 (log q.1+q.1*(-d i-M))) from by convert H using 1 <;> dsimp [M] <;> ring).congr (fun k ↦ ?_)
      unfold p
      have H := GenGammaHeldLayerLimit.signedPar_logDensity (Or.inl rfl) M (M-(-d i))
        (GenGammaHeldLayerLimit.par_location k q.1)
      rw [show M-1*(M-(-d i))= -d i by ring] at H
      exact H.symm
    apply le_of_tendsto (tendsto_finsetSum Finset.univ (fun i _ ↦ hlim i))
    filter_upwards [self_mem_nhdsWithin] with k (hk : 0<k)
    exact hz ⟨p k,GenGammaHeldLayerLimit.par_domain hk hA,rfl⟩

#print axioms global_finite_comparison
#print axioms profile_is_supremum

/-- All positive-width maximizing branches are separated from the
sharp branch at the scaled width, even before the limiting argmax. -/
theorem width_gap_event (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w (hn : 0<n),w∈G n → ∀ q∈profileDomain,
        IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i w)) profileDomain q →
        q.2=0 ∨ 1/2≤q.2 := by
  obtain ⟨r,hr,hsmall⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp TrGammaHeldLayerRate.normalizer_small
  change 0<r at hr
  obtain ⟨G,hG,hb⟩ := positive_collar ha s (e:=a/2) (r:=r) (half_pos ha) hr
  refine ⟨G,hG,?_⟩
  intro n w hn hw q hq hf
  by_cases he : q.2=0
  · exact Or.inl he
  · right
    have he' : 0<q.2 := lt_of_le_of_ne hq.2 (Ne.symm he)
    have hA : 0<q.1 := hq.1
    have hc : 0<q.1/a := div_pos hA ha
    have hnear := hb n w hn hw q hq he' hf
    have hc2 : q.1/a≤2 := (div_le_iff₀ ha).mpr (by linarith [(abs_lt.mp hnear.1).2])
    let k := q.1/a*q.2/(n:ℝ)
    have hk : 0<k := by dsimp [k]; positivity
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    have hnk : (n:ℝ)*k=q.1/a*q.2 := by dsimp [k]; field_simp
    have hnorm := hsmall (show k∈Ioc 0 r from ⟨hk,hnear.2⟩)
    change GammaPowerLayer.normalizer k≤3/4*k at hnorm
    let Z := normalizedSum hn (rawMarks a (fun i : Fin n ↦ s.obs i w)) q.2
    have hZ : 1≤Z := (normalizedSum_bounds hn _ he'.le).1
    have hZ0 : 0<Z := zero_lt_one.trans_le hZ
    have H := profile_gain_nonneg hn (fun i : Fin n ↦ s.obs i w) hq hf
    rw [← hnk] at H
    change 0≤gammaTerm n ((n:ℝ)*k)+(n:ℝ)*k*log ((n:ℝ)*k)-(n:ℝ)*k-(n:ℝ)*k*log Z at H
    have hgamma : gammaTerm n ((n:ℝ)*k)=(n:ℝ)*GammaPowerLayer.normalizer k := by
      unfold gammaTerm GammaPowerLayer.normalizer
      rw [show (n:ℝ)*k/(n:ℝ)=k by field_simp]
      ring
    rw [hgamma] at H
    by_contra! h
    have hnk1 : (n:ℝ)*k≤1 := by
      rw [hnk]
      have hb' := mul_le_mul_of_nonneg_right hc2 he'.le
      linarith
    have hneg := mul_nonpos_of_nonneg_of_nonpos (mul_pos hnR hk).le
      (log_nonpos (mul_pos hnR hk).le hnk1)
    have hpos := mul_nonneg (mul_pos hnR hk).le (log_nonneg hZ)
    nlinarith only [H,hneg,hpos,mul_le_mul_of_nonneg_left hnorm hnR.le,mul_pos hnR hk]

theorem limit_width_gap : ∀ᵐ z ∂law,globalShape z=0 ∨ 1/2≤globalShape z := by
  filter_upwards [global_unique_ae] with z hz
  obtain ⟨t,ht,hm,hu⟩ := hz
  have hE : globalShape z=t := by
    unfold globalShape
    have h : ∃ t≥0,IsMaxOn (globalProfile z) (Ici 0) t := ⟨t,ht,hm⟩
    rw [dite_eq_left h]
    exact hu _ h.choose_spec.1 h.choose_spec.2
  rw [hE]
  by_cases h : t=0
  · exact Or.inl h
  · right
    by_contra! hsmall
    have hp : 0<t := lt_of_le_of_ne ht (Ne.symm h)
    have H := hm (show (0:ℝ)∈Ici 0 from le_rfl)
    change globalProfile z 0≤globalProfile z t at H
    unfold globalProfile Twopiece4UniformSoftmin.edgeProfile at H
    simp only [mul_zero,zero_mul,add_zero,sub_zero] at H
    have hlog := log_nonpos hp.le (by linarith : t≤1)
    have hT := Twopiece4UniformSoftmin.tail_nonneg (fun i ↦ z.2.1+z.2.2+Twopiece4UniformSoftmin.offset z.1 i) z.2.1 t
    have hlogT : 0≤log (1+Twopiece4UniformSoftmin.tail
        (fun i ↦ z.2.1+z.2.2+Twopiece4UniformSoftmin.offset z.1 i) z.2.1 t) :=
      log_nonneg (by linarith)
    nlinarith only [H,mul_nonpos_of_nonneg_of_nonpos ht hlog,
      mul_nonneg ht hlogT,mul_pos hp (show 0<1-eulerMascheroniConstant by linarith [eulerMascheroniConstant_lt_two_thirds])]

noncomputable def hardBranch (u : ℝ) : ℝ := if u=0 then 1 else 0

theorem hardBranch_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ hardBranch (m.estimate n w).2)
      atTop (fun z ↦ hardBranch (globalShape z)) (fun _ ↦ P) law := by
  let f (u : ℝ) := max 0 (1-2*u)
  have hf : Continuous f := continuous_const.max (continuous_const.sub (continuous_const.mul continuous_id))
  have he (u : ℝ) (h : u=0∨1/2≤u) : f u=hardBranch u := by
    rcases h with h|h
    · simp [f,hardBranch,h]
    · have hne : u≠0 := by linarith
      simp [f,hardBranch,hne,max_eq_left (by linarith : 1-2*u≤0)]
  have h := (endpoint_width_limit ha s m hm).continuous_comp continuous_fst |>.continuous_comp hf
  have h' : TendstoInDistribution (fun n w ↦ f (m.estimate n w).2) atTop
      (fun z ↦ hardBranch (globalShape z)) (fun _ ↦ P) law := by
    apply h.congr (fun n ↦ ae_of_all _ fun _ ↦ rfl)
    filter_upwards [limit_width_gap] with z hz
    exact he _ hz
  apply limit_of_sub_tendstoInMeasure h'
  · intro n
    have hm' : Measurable hardBranch := by unfold hardBranch; exact Measurable.ite (measurableSet_singleton 0) measurable_const measurable_const
    exact (hm'.comp (m.measurable_estimate n).snd).aemeasurable
  rw [tendstoInMeasure_iff_norm]
  intro e he'
  obtain ⟨G,hG,hb⟩ := width_gap_event ha s
  let F (n : ℕ) := {w | fitEvent s m n w}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  have H := GenGammaFreePowerConfine.failure_inter hG hF
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hw'
  have heq := he _ (hb n w hn hw'.1 _ (hw'.2 hn).1 (hw'.2 hn).2)
  change e≤‖hardBranch (m.estimate n w).2-f (m.estimate n w).2-0‖ at hw
  rw [heq,sub_self,sub_zero,norm_zero] at hw
  linarith

#print axioms hardBranch_limit
/-- The finite likelihood value sets agree for both power and Pareto
orientation, at any log endpoint. -/
theorem signed_value_set {n : ℕ} (d : Fin n→ℝ) (μ ε : ℝ)
    (hε : ε=1∨ε= -1) :
    ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (μ-ε*d i) p) '' GenGamma.domain)=
      ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (-d i) p) '' GenGamma.domain) := by
  let f := GenGammaFreePowerBulk.signedNormalize μ ε
  have h (p : GenGamma.Parameter) :
      (∑ i,GenGamma.logDensity (μ-ε*d i) p)=∑ i,GenGamma.logDensity (-d i) (f p) := by
    apply Finset.sum_congr rfl
    intro i _
    exact GenGammaFreePowerBulk.signedNormalize_logDensity μ ε (d i) hε p
  ext z
  constructor
  · rintro ⟨p,hp,rfl⟩
    refine ⟨f p,?_,(h p).symm⟩
    rw [← GenGammaFreePowerBulk.signedNormalize_image μ ε hε]
    exact ⟨p,hp,rfl⟩
  · rintro ⟨p,hp,rfl⟩
    have hp' : p∈f '' GenGamma.domain := by
      rw [GenGammaFreePowerBulk.signedNormalize_image μ ε hε]
      exact hp
    obtain ⟨q,hq,rfl⟩ := hp'
    exact ⟨q,hq,h q⟩

theorem signed_profile_is_supremum {n : ℕ} (hn : 0<n) (ha : 0<a)
    (d : Fin n→ℝ) (μ ε : ℝ) (hε : ε=1∨ε= -1)
    {q : ℝ×ℝ} (hq : q∈profileDomain)
    (hup : ∀ p∈GenGamma.domain,(∑ i,GenGamma.logDensity (-d i) p)≤profiled hn a d q) :
    IsLUB ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (μ-ε*d i) p) '' GenGamma.domain)
      (profiled hn a d q) := by
  rw [signed_value_set d μ ε hε]
  exact profile_is_supremum hn ha d hq hup

#print axioms signed_profile_is_supremum

end Asymptotics.LeftGammaClosure
