module

public import Asymptotics.Families.DiscreteGammaDirectional
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

/-- A jointly varying positive shape/rate box has a common two-gamma
density envelope. The reference rate is the lower endpoint of the box. -/
theorem gamma_box_envelope {l H t T : ℝ} (hl : 0<l) (hH : l≤H)
    (ht : 0<t) (hT : t≤T) :
    ∃ C>0, ∀ q ∈ Icc l H ×ˢ Icc t T, ∀ x : ℝ, x≠0 →
      gammaPDFReal q.1 q.2 x ≤ C*(gammaPDFReal l t x+gammaPDFReal H t x) := by
  let K : Set Param := Icc l H ×ˢ Icc t T
  let N (q : Param) := q.2^q.1/Gamma q.1
  have hc : ContinuousOn N K := by
    intro q hq
    have ha : 0<q.1 := hl.trans_le hq.1.1
    have hr : 0<q.2 := ht.trans_le hq.2.1
    unfold N
    exact ((continuous_snd.continuousAt.rpow continuous_fst.continuousAt (Or.inl hr.ne')).div
      ((hasDerivAt_Gamma_of_pos ha).continuousAt.comp continuous_fst.continuousAt)
      (Gamma_pos_of_pos ha).ne').continuousWithinAt
  obtain ⟨q0,hq0,hmax⟩ := (isCompact_Icc.prod isCompact_Icc).exists_isMaxOn
    (show K.Nonempty from ⟨(l,t),⟨le_rfl,hH⟩,⟨le_rfl,hT⟩⟩) hc
  have hn (q : Param) (ha : 0<q.1) (hr : 0<q.2) : 0<N q :=
    div_pos (Real.rpow_pos_of_pos hr _) (Gamma_pos_of_pos ha)
  let m := min (N (l,t)) (N (H,t))
  have hm : 0<m := lt_min (hn _ hl ht) (hn _ (hl.trans_le hH) ht)
  let C := N q0/m
  have hC : 0<C := div_pos (hn _ (hl.trans_le hq0.1.1) (ht.trans_le hq0.2.1)) hm
  refine ⟨C,hC,?_⟩
  intro q hq x hx
  rcases lt_or_gt_of_ne hx with hx|hx
  · simp [gammaPDFReal,not_le.mpr hx]
  have ha : 0<q.1 := hl.trans_le hq.1.1
  have hr : 0<q.2 := ht.trans_le hq.2.1
  have hN : N q≤N q0 := hmax hq
  have he : Real.exp (-(q.2*x))≤Real.exp (-(t*x)) := Real.exp_le_exp.mpr
    (by nlinarith [mul_le_mul_of_nonneg_right hq.2.1 hx.le])
  have hbase (s : ℝ) (hs : 0<s) (hN' : m≤N (s,t)) (hxpow : x^(q.1-1)≤x^(s-1)) :
      gammaPDFReal q.1 q.2 x≤C*gammaPDFReal s t x := by
    have hC' : N q≤C*N (s,t) := calc
      _ ≤ N q0 := hN
      _ = C*m := by unfold C; field_simp
      _ ≤ _ := mul_le_mul_of_nonneg_left hN' hC.le
    rw [gammaPDFReal,gammaPDFReal,ite_eq_left hx.le,ite_eq_left hx.le]
    change N q*x^(q.1-1)*Real.exp (-(q.2*x))≤C*(N (s,t)*x^(s-1)*Real.exp (-(t*x)))
    rw [show C*(N (s,t)*x^(s-1)*Real.exp (-(t*x))) =
      (C*N (s,t))*x^(s-1)*Real.exp (-(t*x)) by ring]
    gcongr
  by_cases hx1 : x≤1
  · have hpow := Real.rpow_le_rpow_of_exponent_ge hx hx1 (show l-1≤q.1-1 by linarith [hq.1.1])
    exact (hbase l hl (min_le_left _ _) hpow).trans
      (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right
        (gammaPDFReal_nonneg (hl.trans_le hH) ht x)) hC.le)
  · have hpow := Real.rpow_le_rpow_of_exponent_le (le_of_not_ge hx1)
        (show q.1-1≤H-1 by linarith [hq.1.2])
    exact (hbase H (hl.trans_le hH) (min_le_right _ _) hpow).trans
      (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (gammaPDFReal_nonneg hl ht x)) hC.le)

/-- Continuity of a weighted gamma integral locally, for integrable
weights under the two endpoint reference laws. -/
theorem weighted_gamma_continuousAt {p : Param} (hp : p ∈ jointDomain)
    {f : ℝ → ℝ} (hf : Measurable f)
    (hL : Integrable f (gammaMeasure (p.1/2) (p.2/2)))
    (hH : Integrable f (gammaMeasure (2*p.1) (p.2/2))) :
    ContinuousAt (fun q : Param ↦ ∫ x,f x*gammaPDFReal q.1 q.2 x) p := by
  have ha : 0<p.1 := hp.1
  have hr : 0<p.2 := hp.2
  obtain ⟨C,hC,hbound⟩ := gamma_box_envelope (show 0<p.1/2 by positivity)
    (show p.1/2≤2*p.1 by linarith) (show 0<p.2/2 by positivity)
    (show p.2/2≤2*p.2 by linarith)
  let K : Set Param := Icc (p.1/2) (2*p.1) ×ˢ Icc (p.2/2) (2*p.2)
  have hK : ∀ᶠ q : Param in 𝓝 p, q∈K := by
    apply Filter.Eventually.and
    · exact continuous_fst.continuousAt (Icc_mem_nhds (by linarith) (by linarith))
    · exact continuous_snd.continuousAt (Icc_mem_nhds (by linarith) (by linarith))
  have hint {a r : ℝ} (ha : 0<a) (hr : 0<r) (hi : Integrable f (gammaMeasure a r)) :
      Integrable (fun x ↦ |f x| *gammaPDFReal a r x) := by
    rw [gammaMeasure] at hi
    change Integrable f (volume.withDensity (fun x ↦ ENNReal.ofReal (gammaPDFReal a r x))) at hi
    rw [integrable_withDensity_iff_integrable_smul'
      ((measurable_gammaPDFReal a r).ennreal_ofReal) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
    apply hi.norm.congr
    apply ae_of_all
    intro x
    change ‖(ENNReal.ofReal (gammaPDFReal a r x)).toReal • f x‖ = |f x| * gammaPDFReal a r x
    rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg ha hr x),smul_eq_mul,Real.norm_eq_abs,abs_mul,
      abs_of_nonneg (gammaPDFReal_nonneg ha hr x),mul_comm]
  have hiL := hint (by positivity : 0<p.1/2) (by positivity : 0<p.2/2) hL
  have hiH := hint (by positivity : 0<2*p.1) (by positivity : 0<p.2/2) hH
  let g (x : ℝ) := C*(|f x| *gammaPDFReal (p.1/2) (p.2/2) x+
    |f x| *gammaPDFReal (2*p.1) (p.2/2) x)
  apply tendsto_integral_filter_of_dominated_convergence g
  · exact Eventually.of_forall fun q ↦ (hf.mul (measurable_gammaPDFReal q.1 q.2)).aestronglyMeasurable
  · filter_upwards [hK] with q hq
    filter_upwards [volume.ae_ne (0:ℝ)] with x hx
    rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (gammaPDFReal_nonneg
      ((by positivity : 0<p.1/2).trans_le hq.1.1) ((by positivity : 0<p.2/2).trans_le hq.2.1) x)]
    have hh := mul_le_mul_of_nonneg_left (hbound q hq x hx) (abs_nonneg (f x))
    unfold g
    nlinarith only [hh]
  · exact (hiL.add hiH).const_mul C
  · filter_upwards [volume.ae_ne (0:ℝ)] with x hx
    have hc : ContinuousAt (fun q : Param ↦ gammaPDFReal q.1 q.2 x) p := by
      rcases lt_or_gt_of_ne hx with hx|hx
      · simp [gammaPDFReal,not_le.mpr hx,continuousAt_const]
      · simp only [gammaPDFReal,ite_eq_left hx.le]
        have h1 : ContinuousAt (fun q : Param ↦ q.2^q.1) p :=
          continuous_snd.continuousAt.rpow continuous_fst.continuousAt (Or.inl hr.ne')
        have h2 : ContinuousAt (fun q : Param ↦ Gamma q.1) p :=
          (hasDerivAt_Gamma_of_pos ha).continuousAt.comp continuous_fst.continuousAt
        have h3 : ContinuousAt (fun q : Param ↦ x^(q.1-1)) p :=
          (continuousAt_const_rpow hx.ne').comp (continuous_fst.continuousAt.sub_const 1)
        have h4 : ContinuousAt (fun q : Param ↦ Real.exp (-(q.2*x))) p := by fun_prop
        exact ((h1.div h2 (Gamma_pos_of_pos ha).ne').mul h3).mul h4
    exact (hc.const_mul (f x)).tendsto

/-- The physical gamma measure integral, with a fixed measurable cell,
inherits the two-reference continuity proof. -/
theorem gamma_setIntegral_continuousAt {p : Param} (hp : p ∈ jointDomain)
    {S : Set ℝ} (hS : MeasurableSet S) {f : ℝ → ℝ} (hf : Measurable f)
    (hL : Integrable f (gammaMeasure (p.1/2) (p.2/2)))
    (hH : Integrable f (gammaMeasure (2*p.1) (p.2/2))) :
    ContinuousAt (fun q : Param ↦ ∫ x in S,f x ∂gammaMeasure q.1 q.2) p := by
  have h := weighted_gamma_continuousAt hp (hf.indicator hS)
    (hL.indicator hS) (hH.indicator hS)
  have ho : IsOpen jointDomain := isOpen_Ioi.prod isOpen_Ioi
  apply h.congr_of_eventuallyEq
  filter_upwards [ho.mem_nhds hp] with q hq
  rw [gammaMeasure]
  change (∫ x in S,f x ∂(volume.withDensity
    (fun x ↦ ENNReal.ofReal (gammaPDFReal q.1 q.2 x))))=_
  rw [setIntegral_withDensity_eq_setIntegral_toReal_smul
    (measurable_gammaPDFReal q.1 q.2).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top) f hS]
  simp_rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg hq.1 hq.2 _),smul_eq_mul]
  rw [← integral_indicator hS]
  congr 1
  funext x
  by_cases hx : x∈S <;> simp [hx,mul_comm]

theorem directional_stat_integrable {a r : ℝ} (ha : 0<a) (hr : 0<r)
    (h : Param) : Integrable (Asymptotics.Gamma.directionStatistic h) (gammaMeasure a r) := by
  let := isProbabilityMeasure_gammaMeasure ha hr
  exact (Asymptotics.Gamma.directional_partition_moments (p:=(a,r)) ⟨ha,hr⟩ h).1.integrable (by norm_num)

theorem directional_stat_sq_integrable {a r : ℝ} (ha : 0<a) (hr : 0<r)
    (h : Param) : Integrable (fun x ↦ (Asymptotics.Gamma.directionStatistic h x)^2)
      (gammaMeasure a r) :=
  (Asymptotics.Gamma.directional_partition_moments (p:=(a,r)) ⟨ha,hr⟩ h).1.integrable_sq

theorem directional_raw_continuousAt {p : Param} (hp : p ∈ jointDomain) (h : Param)
    {S : Set ℝ} (hS : MeasurableSet S) :
    ContinuousAt (fun q : Param ↦ ∫ x in S,Asymptotics.Gamma.directionStatistic h x
      ∂gammaMeasure q.1 q.2) p ∧
    ContinuousAt (fun q : Param ↦ ∫ x in S,(Asymptotics.Gamma.directionStatistic h x)^2
      ∂gammaMeasure q.1 q.2) p := by
  have ha : 0<p.1 := hp.1
  have hr : 0<p.2 := hp.2
  have hm : Measurable (Asymptotics.Gamma.directionStatistic h) := by
    unfold Asymptotics.Gamma.directionStatistic
    fun_prop
  exact ⟨gamma_setIntegral_continuousAt hp hS hm
    (directional_stat_integrable (by positivity) (by positivity) h)
    (directional_stat_integrable (by positivity) (by positivity) h),
    gamma_setIntegral_continuousAt hp hS (hm.pow_const 2)
    (directional_stat_sq_integrable (by positivity) (by positivity) h)
    (directional_stat_sq_integrable (by positivity) (by positivity) h)⟩

/-- Joint continuity of the raw conditional directional moments follows
from the three fixed directions (1,0), (0,1), and (1,1). -/
theorem directional_raw_joint_continuousAt {p h : Param} (hp : p ∈ jointDomain)
    {S : Set ℝ} (hS : MeasurableSet S) :
    ContinuousAt (fun v : Param × Param ↦ ∫ x in S,
      Asymptotics.Gamma.directionStatistic v.2 x ∂gammaMeasure v.1.1 v.1.2) (p,h) ∧
    ContinuousAt (fun v : Param × Param ↦ ∫ x in S,
      (Asymptotics.Gamma.directionStatistic v.2 x)^2 ∂gammaMeasure v.1.1 v.1.2) (p,h) := by
  let T := Asymptotics.Gamma.directionStatistic
  let U (q : Param) (h : Param) := ∫ x in S,T h x ∂gammaMeasure q.1 q.2
  let V (q : Param) (h : Param) := ∫ x in S,(T h x)^2 ∂gammaMeasure q.1 q.2
  have heq1 (q w : Param) (hq : q ∈ jointDomain) :
      U q w=w.1*U q (1,0)+w.2*U q (0,1) := by
    unfold U
    have he : T w=fun x ↦ w.1*T (1,0) x+w.2*T (0,1) x := by
      funext x
      unfold T Asymptotics.Gamma.directionStatistic
      ring
    rw [he]
    have hA : (∫ x in S,w.1*T (1,0) x+w.2*T (0,1) x ∂gammaMeasure q.1 q.2) =
        (∫ x in S,w.1*T (1,0) x ∂gammaMeasure q.1 q.2)+
        ∫ x in S,w.2*T (0,1) x ∂gammaMeasure q.1 q.2 :=
      integral_add ((directional_stat_integrable hq.1 hq.2 (1,0)).const_mul _).integrableOn
        ((directional_stat_integrable hq.1 hq.2 (0,1)).const_mul _).integrableOn
    rw [hA,integral_const_mul,integral_const_mul]
  have heq2 (q w : Param) (hq : q ∈ jointDomain) :
      V q w=w.1^2*V q (1,0)+w.2^2*V q (0,1)+
        w.1*w.2*(V q (1,1)-V q (1,0)-V q (0,1)) := by
    have hA : (fun x ↦ (T w x)^2) =
        fun x ↦ w.1^2*(T (1,0) x)^2+w.2^2*(T (0,1) x)^2+
          w.1*w.2*((T (1,1) x)^2-(T (1,0) x)^2-(T (0,1) x)^2) := by
      funext x
      unfold T Asymptotics.Gamma.directionStatistic
      ring
    let ρ := (gammaMeasure q.1 q.2).restrict S
    have h1 := (directional_stat_sq_integrable hq.1 hq.2 (1,0)).integrableOn (s:=S)
    have h2 := (directional_stat_sq_integrable hq.1 hq.2 (0,1)).integrableOn (s:=S)
    have h3 := (directional_stat_sq_integrable hq.1 hq.2 (1,1)).integrableOn (s:=S)
    unfold V
    rw [hA]
    change (∫ x,w.1^2*(T (1,0) x)^2+w.2^2*(T (0,1) x)^2+
          w.1*w.2*((T (1,1) x)^2-(T (1,0) x)^2-(T (0,1) x)^2) ∂ρ)=_
    have hB : (∫ x,w.1^2*(T (1,0) x)^2+w.2^2*(T (0,1) x)^2+
          w.1*w.2*((T (1,1) x)^2-(T (1,0) x)^2-(T (0,1) x)^2) ∂ρ)=
        (∫ x,w.1^2*(T (1,0) x)^2+w.2^2*(T (0,1) x)^2 ∂ρ)+
        ∫ x,w.1*w.2*((T (1,1) x)^2-(T (1,0) x)^2-(T (0,1) x)^2) ∂ρ :=
      integral_add (μ:=ρ) ((h1.const_mul _).add (h2.const_mul _))
        (((h3.sub h1).sub h2).const_mul _)
    have hC : (∫ x,w.1^2*(T (1,0) x)^2+w.2^2*(T (0,1) x)^2 ∂ρ)=
        (∫ x,w.1^2*(T (1,0) x)^2 ∂ρ)+∫ x,w.2^2*(T (0,1) x)^2 ∂ρ :=
      integral_add (μ:=ρ) (h1.const_mul _) (h2.const_mul _)
    have hD : (∫ x,(T (1,1) x)^2-(T (1,0) x)^2-(T (0,1) x)^2 ∂ρ)=
        (∫ x,(T (1,1) x)^2-(T (1,0) x)^2 ∂ρ)-∫ x,(T (0,1) x)^2 ∂ρ :=
      integral_sub (μ:=ρ) (h3.sub h1) h2
    have hE : (∫ x,(T (1,1) x)^2-(T (1,0) x)^2 ∂ρ)=
        (∫ x,(T (1,1) x)^2 ∂ρ)-∫ x,(T (1,0) x)^2 ∂ρ :=
      integral_sub (μ:=ρ) h3 h1
    rw [hB,hC,integral_const_mul,integral_const_mul,integral_const_mul,hD,hE]
  have h1 := directional_raw_continuousAt hp (1,0) hS
  have h2 := directional_raw_continuousAt hp (0,1) hS
  have h3 := directional_raw_continuousAt hp (1,1) hS
  have hU1 : ContinuousAt (fun q ↦ U q (1,0)) p := h1.1
  have hU2 : ContinuousAt (fun q ↦ U q (0,1)) p := h2.1
  have hV1 : ContinuousAt (fun q ↦ V q (1,0)) p := h1.2
  have hV2 : ContinuousAt (fun q ↦ V q (0,1)) p := h2.2
  have hV3 : ContinuousAt (fun q ↦ V q (1,1)) p := h3.2
  have hmem : ∀ᶠ v : Param × Param in 𝓝 (p,h), v.1 ∈ jointDomain :=
    continuous_fst.continuousAt ((isOpen_Ioi.prod isOpen_Ioi).mem_nhds hp)
  have hU1' : ContinuousAt (fun v : Param × Param ↦ U v.1 (1,0)) (p,h) :=
    ContinuousAt.comp (g:=fun q ↦ U q (1,0)) (f:=Prod.fst) hU1 (continuous_fst.continuousAt (x:=(p,h)))
  have hU2' : ContinuousAt (fun v : Param × Param ↦ U v.1 (0,1)) (p,h) :=
    ContinuousAt.comp (g:=fun q ↦ U q (0,1)) (f:=Prod.fst) hU2 (continuous_fst.continuousAt (x:=(p,h)))
  have hV1' : ContinuousAt (fun v : Param × Param ↦ V v.1 (1,0)) (p,h) :=
    ContinuousAt.comp (g:=fun q ↦ V q (1,0)) (f:=Prod.fst) hV1 (continuous_fst.continuousAt (x:=(p,h)))
  have hV2' : ContinuousAt (fun v : Param × Param ↦ V v.1 (0,1)) (p,h) :=
    ContinuousAt.comp (g:=fun q ↦ V q (0,1)) (f:=Prod.fst) hV2 (continuous_fst.continuousAt (x:=(p,h)))
  have hV3' : ContinuousAt (fun v : Param × Param ↦ V v.1 (1,1)) (p,h) :=
    ContinuousAt.comp (g:=fun q ↦ V q (1,1)) (f:=Prod.fst) hV3 (continuous_fst.continuousAt (x:=(p,h)))
  constructor
  · have hU : ContinuousAt (fun v : Param × Param ↦
        v.2.1*U v.1 (1,0)+v.2.2*U v.1 (0,1)) (p,h) := by
      exact (continuous_snd.fst.continuousAt.mul hU1').add (continuous_snd.snd.continuousAt.mul hU2')
    apply hU.congr_of_eventuallyEq
    exact hmem.mono fun v hv ↦ heq1 v.1 v.2 hv
  · have hV : ContinuousAt (fun v : Param × Param ↦
        v.2.1^2*V v.1 (1,0)+v.2.2^2*V v.1 (0,1)+
          v.2.1*v.2.2*(V v.1 (1,1)-V v.1 (1,0)-V v.1 (0,1))) (p,h) := by
      exact (((continuous_snd.fst.continuousAt.pow 2).mul hV1').add
        ((continuous_snd.snd.continuousAt.pow 2).mul hV2')).add
        ((continuous_snd.fst.continuousAt.mul continuous_snd.snd.continuousAt).mul
          ((hV3'.sub hV1').sub hV2'))
    apply hV.congr_of_eventuallyEq
    exact hmem.mono fun v hv ↦ heq2 v.1 v.2 hv

end Asymptotics.DiscreteGamma

end
