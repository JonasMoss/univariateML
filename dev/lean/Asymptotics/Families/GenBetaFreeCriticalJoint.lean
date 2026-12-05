module

public import Asymptotics.Families.GenBetaFreeMixedClip

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.GenBetaFreeCriticalJoint

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalFreeContrast
open GenBetaConditionalTransfer GenBetaHeldPowerMixed GenBetaFreeMixedUniform GenBetaFreeMixedJoint
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "r" => Endpoint.criticalRate

noncomputable def coefficient (p : V) := NSBetaEdge.coefficient (p 2) (p 1)/2

noncomputable def endpointScore (p : V) (hp : p∈positiveDomain)
    (s : IIDSample P (physicalLaw 0 p)) :=
  NSBetaCriticalJoint.endpointScore (betaTruth p) (GenBetaEdge.poweredSample hp s)

noncomputable def oracle (p : V) (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) : ℝ×F :=
  (endpointScore p hp s n w/coefficient p,normalizedScore s (influence p e) n w)

noncomputable def quadratic (p : V) (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  endpointScore p hp s n w*z.1-coefficient p*z.1^2/2+
    GenBetaConditionalFreeFit.quadratic p e s n w z.2

theorem coefficient_pos {p : V} (hp : p∈positiveDomain) : 0<coefficient p :=
  NSBetaCriticalJoint.coefficient_pos (p:=betaTruth p) hp.2.2 hp.2.1

theorem oracle_limit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2=2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    TendstoInDistribution (oracle p hp.1 e s) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  have hc := coefficient_pos hp.1
  let Q := (gaussianReal 0 (coefficient p).toNNReal).prod (multivariateGaussian 0 (freeInformation p e)⁻¹)
  let R := (gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod (multivariateGaussian 0 (freeInformation p e)⁻¹)
  let T : ℝ×F→ℝ×F := Prod.map (fun x ↦ x/coefficient p) id
  have hT : Continuous T := (continuous_id.div_const _).prodMap continuous_id
  have H := (GenBetaPoweredNuisance.critical_score_joint hp ha e s).continuous_comp hT
  have hmap : Q.map T=R := by
    unfold Q R T
    rw [← Measure.map_prod_map _ _ (show Measurable (fun x : ℝ ↦ x/coefficient p) by fun_prop) measurable_id,
      Measure.map_id,gaussianReal_map_div_const,zero_div]
    congr 2
    apply NNReal.eq
    simp only [NNReal.coe_div,Real.coe_toNNReal _ hc.le,NNReal.coe_mk,
      Real.coe_toNNReal _ (inv_nonneg.mpr hc.le)]
    field_simp [hc.ne']
  let : IsProbabilityMeasure (Q.map (T ∘ id)) :=
    (Measure.isProbabilityMeasure_map_iff (hT.measurable.comp measurable_id).aemeasurable).mpr inferInstance
  have hEq : (⟨Q.map (T ∘ id),inferInstance⟩ : ProbabilityMeasure (ℝ×F)) =
      ⟨R.map id,inferInstance⟩ := by
    apply Subtype.ext
    change Q.map (T ∘ id)=R.map id
    rw [Function.comp_id,hmap,Measure.map_id]
  refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
  exact hEq ▸ H.tendsto

theorem quadratic_gap {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ κ>0,∀ n w z,κ*‖z-oracle p hp.1 e s n w‖^2≤
      quadratic p hp.1 e s n w (oracle p hp.1 e s n w)-quadratic p hp.1 e s n w z := by
  obtain ⟨κr,hκr,hR⟩ := GenBetaConditionalFreeFit.quadratic_gap hp e s
  let c := coefficient p
  have hc := coefficient_pos hp.1
  let κ := min (c/2) κr
  refine ⟨κ,lt_min (half_pos hc) hκr,?_⟩
  intro n w z
  let o := oracle p hp.1 e s n w
  have hA : c*o.1=endpointScore p hp.1 s n w := by
    change c*(endpointScore p hp.1 s n w/c)=_
    field_simp [show c≠0 from hc.ne']
  have hr := hR n w z.2
  change κr*‖z.2-o.2‖^2≤GenBetaConditionalFreeFit.quadratic p e s n w o.2-
    GenBetaConditionalFreeFit.quadratic p e s n w z.2 at hr
  have he : quadratic p hp.1 e s n w o-quadratic p hp.1 e s n w z =
      c*(z.1-o.1)^2/2+
      (GenBetaConditionalFreeFit.quadratic p e s n w o.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2) := by
    unfold quadratic
    change endpointScore p hp.1 s n w*o.1-c*o.1^2/2+_-
      (endpointScore p hp.1 s n w*z.1-c*z.1^2/2+_)=_
    rw [← hA]
    ring
  rw [he]
  have hleft : κ* |z.1-o.1|^2≤c*(z.1-o.1)^2/2 := by
    rw [sq_abs]
    exact (mul_le_mul_of_nonneg_right (min_le_left (c/2) κr) (sq_nonneg _)).trans_eq (by ring)
  have hright := (mul_le_mul_of_nonneg_right (min_le_right (c/2) κr)
    (sq_nonneg ‖z.2-o.2‖)).trans hr
  have hκ0 : 0≤κ := (lt_min (half_pos hc) hκr).le
  change κ*max ‖z.1-o.1‖ ‖z.2-o.2‖^2≤_
  rw [Real.norm_eq_abs]
  rcases le_total |z.1-o.1| ‖z.2-o.2‖ with h|h
  · rw [max_eq_right h]
    exact hright.trans (le_add_of_nonneg_left (by positivity))
  · rw [max_eq_left h]
    exact hleft.trans (le_add_of_nonneg_right ((mul_nonneg hκ0 (sq_nonneg _)).trans hright))

/-- Uniform clearance of the powered sample at the critical scale. -/
theorem clearance_probability {p : V} (hp : p∈positiveDomain) (ha : p 2=2)
    (s : IIDSample P (physicalLaw 0 p)) (M : ℝ) (hM : 0<M) :
    Tendsto (fun n ↦ P {w | ∃ i : Fin n,transform (p 0) (s.obs i w)≤(M+1)/r n})
      atTop (𝓝 0) := by
  let bs := GenBetaEdge.poweredSample hp s
  let := isProbabilityMeasureBeta hp.2.2 hp.2.1
  have he : Edge.EdgeLaw (betaMeasure (p 2) (p 1)) (coefficient p) 2 := by
    simpa [coefficient,ha] using (NSBetaEdge.edge hp.2.2 hp.2.1).1
  have H := (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
    (Edge.Gaussian.critical_clearance he bs (M+1) (by positivity))
  apply H.congr'
  filter_upwards with n
  congr 1
  ext w
  constructor
  · rintro ⟨i,h⟩
    exact ⟨i,by simpa only [bs,GenBetaEdge.poweredSample_obs,transform] using h⟩
  · rintro ⟨i,h⟩
    exact ⟨i,by simpa only [bs,GenBetaEdge.poweredSample_obs,transform] using h⟩


theorem uniform_quadratic {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2=2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ z : ℝ×F,‖z‖≤M ∧
      ε≤|jointContrast p e r s n w z-quadratic p hp.1 e s n w z|}) atTop (𝓝 0) := by
  let W := 1+3*M
  have hW : 1≤W := by unfold W; linarith
  let U := 2*M/(p 0)
  have hU : 0<U := by dsimp [U]; positivity [hp.1.1]
  have hC := clearance_probability hp.1 ha s M hM
  have hR := regular_quadratic_restrict hp e s M (ε/3) hM (by positivity)
  have hM' := uniform_mixed hp.1 (by linarith) s r Endpoint.criticalRate_atTop
    Endpoint.GPDJoint.critical_sqrt_ratio U M W (ε/3) hU hM hW (by positivity)
  have hE := NSBetaCriticalJoint.uniform_endpoint (p:=betaTruth p) ha hp.1.2.1
    (GenBetaEdge.poweredSample hp.1 s) M (ε/3) hM (by positivity)
  have H := ((hC.add hR).add hM').add hE
  simp only [add_zero] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (2*M)),
    scaled_near hp.1 e M 1 one_pos,eventually_gt_atTop (0:ℕ)] with n hRate hNear hn
  have hr0 : 0<r n := by linarith
  let A := {w | ∃ i : Fin n,transform (p 0) (s.obs i w)≤(M+1)/r n}
  let B := {w | ∃ v : F,‖v‖≤M ∧
    ε/3≤|fixedContrast p e s n w v-⟪regularScore p e s n w,v⟫+
      ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (freeInformation p e) v,v⟫/2|}
  let D := {w | ∃ u : ℝ,∃ q : V,|u|≤U/r n ∧ q∈positiveDomain ∧
    ‖q-p‖≤M/sqrt (n:ℝ) ∧ (∀ i : Fin n,s.obs i w/W≤s.obs i w+u) ∧
    ε/3≤|mixedContrast (fun i : Fin n ↦ s.obs i w) p q u|}
  let E := {w | ∃ v : ℝ,|v|≤M ∧ ε/3≤|endpointContrast p r s n w v-
    endpointScore p hp.1 s n w*v+coefficient p*v^2/2|}
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr (GenBetaEdge.edge hp.1).1.distance_pos
  have hsub : {w | ∃ z : ℝ×F,‖z‖≤M ∧
      ε≤|jointContrast p e r s n w z-quadratic p hp.1 e s n w z|} ≤ᵐ[P] ((A∪B)∪D)∪E := by
    filter_upwards [hpos] with w hw
    rintro ⟨z,hnorm,herr⟩
    by_contra hbad
    have hz1 : |z.1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hnorm)
    have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hnorm)
    let u := z.1/r n
    let q := scaledNuisance p e n z.2
    have hu : |u|≤M/r n := by unfold u; rw [abs_div,abs_of_pos hr0]; gcongr
    have hu' : |u|≤1/2 := hu.trans ((div_le_iff₀ hr0).mpr (by linarith))
    have hg (i : Fin n) : 1≤r n*(transform (p 0) (s.obs i w)+u) := by
      have h := lt_of_not_ge (fun h ↦ hbad (Or.inl (Or.inl (Or.inl ⟨i,h⟩))) :
        ¬transform (p 0) (s.obs i w)≤(M+1)/r n)
      have hh := (div_lt_iff₀ hr0).mp h
      unfold u
      rw [mul_add,show r n*(z.1/r n)=z.1 by field_simp [hr0.ne']]
      linarith [neg_abs_le z.1]
    have hgap (i : Fin n) : 0<transform (p 0) (s.obs i w)+u := by
      exact (div_pos one_pos hr0).trans_le ((div_le_iff₀ hr0).mpr (by linarith [hg i])) 
    have hW' : 0<1+u := by linarith [neg_abs_le u]
    have hG (i : Fin n) : s.obs i w/W≤s.obs i w-threshold (p 0) u := by
      simpa [W] using clearance_ratio hp.1.1 (hw i) hr0 one_pos hM.le hu' hu (hg i)
    have hshift : |-threshold (p 0) u|≤U/r n := by
      rw [abs_neg]
      apply (threshold_abs_bound hp.1.1 hu').trans
      have H := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hu (by norm_num : (0:ℝ)≤2))
        hp.1.1.le
      exact H.trans_eq (by unfold U; ring)
    have hq := (hNear z.2 hz2).1
    have hqn : ‖q-p‖≤M/sqrt (n:ℝ) := by rw [scaled_norm p e hn]; gcongr
    have hC' : |fixedContrast p e s n w z.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2|<ε/3 := by
      apply lt_of_not_ge
      intro h
      apply hbad
      left; left; right
      exact ⟨z.2,hz2,by unfold GenBetaConditionalFreeFit.quadratic at h; convert h using 2 <;> ring⟩
    have hD' : |mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u)|<ε/3 :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨_,q,hshift,hq,hqn,
        (fun i ↦ by simpa only [← sub_eq_add_neg] using hG i),h⟩))
    have hE' : |endpointContrast p r s n w z.1-endpointScore p hp.1 s n w*z.1+
        coefficient p*z.1^2/2|<ε/3 :=
      lt_of_not_ge fun h ↦ hbad (Or.inr ⟨z.1,hz1,h⟩)
    rw [contrast_factorization hp.1 e r s n w z (fun i ↦ hw i) hW' hgap] at herr
    unfold quadratic at herr
    have he : endpointContrast p r s n w z.1+fixedContrast p e s n w z.2+
      mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u)-
      (endpointScore p hp.1 s n w*z.1-coefficient p*z.1^2/2+GenBetaConditionalFreeFit.quadratic p e s n w z.2)=
      (fixedContrast p e s n w z.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2+
      mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u))+
        (endpointContrast p r s n w z.1-endpointScore p hp.1 s n w*z.1+coefficient p*z.1^2/2) := by ring
    rw [he] at herr
    have H := (abs_add_le (fixedContrast p e s n w z.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2+
      mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u))
      (endpointContrast p r s n w z.1-endpointScore p hp.1 s n w*z.1+coefficient p*z.1^2/2)).trans
      (add_le_add_left (abs_add_le (fixedContrast p e s n w z.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2)
       (mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u))) _)
    linarith [herr.trans H,hC',hD',hE']
  have hP := (measure_mono_ae hsub).trans ((measure_union_le _ _).trans
    (add_le_add ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl))
  have hEq : E={w | ∃ v : ℝ,|v|≤M ∧
      ε/3≤|NSBetaMixedContrast.contrast (fun i : Fin n ↦ (GenBetaEdge.poweredSample hp.1 s).obs i w)
        (betaTruth p 0) (betaTruth p 1) (v/NSBetaCriticalJoint.rate n) 0-
        NSBetaMixedContrast.contrast (fun i : Fin n ↦ (GenBetaEdge.poweredSample hp.1 s).obs i w)
        (betaTruth p 0) (betaTruth p 1) 0 0-
        NSBetaCriticalJoint.endpointScore (betaTruth p) (GenBetaEdge.poweredSample hp.1 s) n w*v+
        NSBetaCriticalJoint.coefficient (betaTruth p)*v^2/2|} := by
    ext w
    simp only [E,endpointContrast,endpointScore,coefficient,GenBetaEdge.poweredSample_obs,
      transform,show betaTruth p 0=p 2 from rfl,show betaTruth p 1=p 1 from rfl,
      NSBetaCriticalJoint.coefficient,NSBetaCriticalJoint.rate]
  rw [hEq] at hP
  exact hP

end Asymptotics.GenBetaFreeCriticalJoint
