module

public import Asymptotics.Families.GenBetaFreeMixedJoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenBetaFreeFractionalJoint

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalFreeContrast
open GenBetaConditionalTransfer GenBetaHeldPowerMixed GenBetaFreeMixedUniform GenBetaFreeMixedJoint
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "B" => EuclideanSpace ℝ (Fin 2)

noncomputable def rate (p : V) := NSBetaFractionalClearance.rate (p 2) (p 1)

noncomputable def oracle (p : V) (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) : ℝ×F :=
  (NSBetaEdge.widthStatistic (GenBetaEdge.poweredSample hp s) (rate p) n w,
    normalizedScore s (influence p e) n w)

noncomputable def betaOracle (p : V) (hp : p∈positiveDomain)
    (s : IIDSample P (physicalLaw 0 p)) :=
  NSBetaFractionalJoint.oracle (betaTruth p) (Function.Embedding.refl (Fin 2))
    (GenBetaEdge.poweredSample hp s)

noncomputable def radius (p : V) (hp : p∈positiveDomain) (s : IIDSample P (physicalLaw 0 p)) :=
  NSBetaFractionalJoint.radius (betaTruth p) (Function.Embedding.refl (Fin 2))
    (GenBetaEdge.poweredSample hp s)

theorem oracle_limit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : 1<p 2) (ha2 : p 2<2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    TendstoInDistribution (oracle p hp.1 e s) atTop id (fun _ ↦ P)
      (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) :=
  GenBetaPoweredNuisance.fractional_oracle_limit hp ha ha2 e s

theorem radius_probability {p : V} (hp : p∈positiveDomain) (ha : 1<p 2) (ha2 : p 2<2)
    (s : IIDSample P (physicalLaw 0 p)) (η : ℝ≥0∞) (hη : 0<η) :
    ∃ δ>0,∀ᶠ n in atTop,P {w | radius p hp s n w≤δ}<η :=
  NSBetaFractionalJoint.radius_probability (p:=betaTruth p) ha ha2 hp.2.1
    (GenBetaEdge.poweredSample hp s) (Function.Embedding.refl (Fin 2)) η hη

theorem radius_measurable {p : V} (hp : p∈positiveDomain) (ha : 1<p 2) (ha2 : p 2<2)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) :
    AEMeasurable (radius p hp s n) P :=
  NSBetaFractionalJoint.radius_measurable (p:=betaTruth p) ha ha2 hp.2.1
    (GenBetaEdge.poweredSample hp s) (Function.Embedding.refl (Fin 2)) n

theorem radius_le_one {p : V} (hp : p∈positiveDomain) (s : IIDSample P (physicalLaw 0 p))
    (n : ℕ) (w : Ω) : radius p hp s n w≤1 :=
  NSBetaFractionalJoint.radius_le_one _ _ _ _ _

theorem beta_window {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) {n : ℕ} {w : Ω} {z : ℝ×F}
    (hz : z∈Metric.closedBall (oracle p hp e s n w) (radius p hp s n w)) :
    (z.1,(betaOracle p hp s n w).2)∈Metric.closedBall (betaOracle p hp s n w) (radius p hp s n w) := by
  have H := Metric.mem_closedBall.mp hz
  rw [dist_eq_norm,Prod.norm_def,Prod.fst_sub,Prod.snd_sub] at H
  apply Metric.mem_closedBall.mpr
  rw [dist_eq_norm,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,sub_self,norm_zero,max_eq_left (norm_nonneg _)]
  exact (le_max_left _ _).trans H

theorem window_feasible {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) {n : ℕ} {w : Ω} {z : ℝ×F}
    (hn : 0<n) (hr : 0<rate p n) (hR : 0<radius p hp s n w)
    (hz : z∈Metric.closedBall (oracle p hp e s n w) (radius p hp s n w)) :
    radius p hp s n w≤rate p n+z.1 ∧
      ∀ i : Fin n,radius p hp s n w≤rate p n*transform (p 0) (s.obs i w)+z.1 := by
  have H := NSBetaFractionalJoint.window_feasible (p:=betaTruth p) hn hr hR (beta_window hp e s hz)
  refine ⟨H.1,fun i ↦ ?_⟩
  have hi := H.2 i
  rw [GenBetaEdge.poweredSample_obs] at hi
  exact hi

theorem window_norm {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) {n : ℕ} {w : Ω} {z : ℝ×F}
    {R : ℝ} (ho : ‖oracle p hp e s n w‖≤R)
    (hz : z∈Metric.closedBall (oracle p hp e s n w) (radius p hp s n w)) :
    ‖z‖≤R+1 := by
  have h := norm_add_le (z-oracle p hp e s n w) (oracle p hp e s n w)
  rw [sub_add_cancel] at h
  have hh : ‖z-oracle p hp e s n w‖≤1 :=
    (by simpa [dist_eq_norm] using Metric.mem_closedBall.mp hz :
      ‖z-oracle p hp e s n w‖≤radius p hp s n w).trans (radius_le_one hp s n w)
  linarith

/-- Endpoint gap from the beta oracle and free-power information
curvature combine on the same adaptive window. -/
theorem separated_gap_probability {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (ha : 1<p 2) (ha2 : p 2<2) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (η : ℝ≥0∞) (hη : 0<η) :
    ∃ κ>0,∀ᶠ n in atTop,P {w | ∃ z∈Metric.closedBall (oracle p hp.1 e s n w) (radius p hp.1 s n w),
      separated p e (rate p) s n w (oracle p hp.1 e s n w)-separated p e (rate p) s n w z<
        κ*‖z-oracle p hp.1 e s n w‖^2}<η := by
  obtain ⟨κb,hκb,hB⟩ := NSBetaFractionalJoint.separated_gap_probability (p:=betaTruth p)
    ha ha2 hp.1.2.1 (GenBetaEdge.poweredSample hp.1 s) (Function.Embedding.refl (Fin 2)) η hη
  obtain ⟨κr,hκr,hR⟩ := GenBetaConditionalFreeFit.quadratic_gap hp e s
  let κ := min κb κr
  refine ⟨κ,lt_min hκb hκr,?_⟩
  filter_upwards [hB] with n hn
  apply (measure_mono ?_).trans_lt hn
  rintro w ⟨z,hz,hbad⟩
  let o := oracle p hp.1 e s n w
  let ob := betaOracle p hp.1 s n w
  let zb : ℝ×B := (z.1,ob.2)
  refine ⟨zb,beta_window hp.1 e s hz,?_⟩
  by_contra! h
  have he (x : ℝ×B) :
      NSBetaFractionalJoint.separated (betaTruth p) (Function.Embedding.refl (Fin 2))
        (GenBetaEdge.poweredSample hp.1 s) n w x =
      endpointContrast p (rate p) s n w x.1+
       (⟪NSBetaCriticalJoint.regularScore (betaTruth p) (Function.Embedding.refl (Fin 2))
          (GenBetaEdge.poweredSample hp.1 s) n w,x.2⟫-
        ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (NSBetaMixedScores.freeInfo (betaTruth p)
          (Function.Embedding.refl (Fin 2))) x.2,x.2⟫/2) := by
    unfold NSBetaFractionalJoint.separated endpointContrast
    simp_rw [GenBetaEdge.poweredSample_obs]
    unfold transform rate
    simp only [show (betaTruth p) 0=p 2 from rfl,show (betaTruth p) 1=p 1 from rfl]
    change _ - _ + _ - _ = _ - _ + (_ - _)
    ring
  have hβ : κb* |z.1-o.1|^2≤endpointContrast p (rate p) s n w o.1-
      endpointContrast p (rate p) s n w z.1 := by
    change κb*‖zb-ob‖^2≤NSBetaFractionalJoint.separated (betaTruth p) (Function.Embedding.refl (Fin 2))
      (GenBetaEdge.poweredSample hp.1 s) n w ob-
      NSBetaFractionalJoint.separated (betaTruth p) (Function.Embedding.refl (Fin 2))
      (GenBetaEdge.poweredSample hp.1 s) n w zb at h
    rw [he,he,Prod.norm_def,Prod.fst_sub,Prod.snd_sub] at h
    change κb*max ‖z.1-o.1‖ ‖ob.2-ob.2‖^2≤_ at h
    rw [sub_self,norm_zero,max_eq_left (norm_nonneg _),Real.norm_eq_abs] at h
    dsimp only [zb] at h
    have heq : ob.1=o.1 := rfl
    rw [heq] at h
    linarith
  have hr := hR n w z.2
  change κr*‖z.2-o.2‖^2≤_ at hr
  have hκ0 : 0≤κ := (lt_min hκb hκr).le
  have hβ' := (mul_le_mul_of_nonneg_right (min_le_left κb κr) (sq_nonneg |z.1-o.1|)).trans hβ
  have hr' := (mul_le_mul_of_nonneg_right (min_le_right κb κr) (sq_nonneg ‖z.2-o.2‖)).trans hr
  have hsum : κ*‖z-o‖^2≤κ* |z.1-o.1|^2+κ*‖z.2-o.2‖^2 := by
    change κ*max ‖z.1-o.1‖ ‖z.2-o.2‖^2≤_
    rw [Real.norm_eq_abs]
    rcases le_total |z.1-o.1| ‖z.2-o.2‖ with h|h
    · rw [max_eq_right h]; exact le_add_of_nonneg_left (mul_nonneg hκ0 (sq_nonneg _))
    · rw [max_eq_left h]; exact le_add_of_nonneg_right (mul_nonneg hκ0 (sq_nonneg _))
  change endpointContrast p (rate p) s n w o.1+GenBetaConditionalFreeFit.quadratic p e s n w o.2-
    (endpointContrast p (rate p) s n w z.1+GenBetaConditionalFreeFit.quadratic p e s n w z.2)<κ*‖z-o‖^2 at hbad
  change κ*|z.1-o.1|^2≤_ at hβ'
  change κ*‖z.2-o.2‖^2≤GenBetaConditionalFreeFit.quadratic p e s n w o.2-
    GenBetaConditionalFreeFit.quadratic p e s n w z.2 at hr'
  linarith [hsum,hβ',hr']


theorem uniform_separated {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (ha : 1<p 2) (ha2 : p 2<2) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ z∈Metric.closedBall (oracle p hp.1 e s n w) (radius p hp.1 s n w),
      ε≤|jointContrast p e (rate p) s n w z-separated p e (rate p) s n w z|}) atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability (p 2)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 2)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 2)))
  have hr := Edge.scale_tendsto (NSBetaEdge.edge hp.1.2.2 hp.1.2.1).1
  have hratio := NSBetaFractionalJoint.sqrt_ratio hp.1.2.2 hp.1.2.1 ha2
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit hp ha ha2 e s) (η/4) hη4
  obtain ⟨δ,hδ,hD⟩ := radius_probability hp.1 ha ha2 s (η/4) hη4
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  let W := 1+3*M/δ
  have hW : 1≤W := by unfold W; linarith [div_nonneg (show 0≤3*M by positivity) hδ.le]
  let U := 2*M/(p 0)
  have hU : 0<U := by dsimp [U]; positivity [hp.1.1]
  have H1 := regular_quadratic_restrict hp e s M (ε/2) hM (by positivity)
  have H2 := uniform_mixed hp.1 ha s (rate p) hr hratio U M W (ε/2) hU hM hW (by positivity)
  filter_upwards [hT,hD,H1.eventually (Iio_mem_nhds hη4),H2.eventually (Iio_mem_nhds hη4),
    hr.eventually (eventually_gt_atTop (2*M)),scaled_near hp.1 e M 1 one_pos,
    eventually_gt_atTop (0:ℕ)] with n hT hD H1 H2 hRate hNear hn
  change 2*M<rate p n at hRate
  have hr0 : 0<rate p n := by linarith
  let A := {w | R<‖oracle p hp.1 e s n w‖}
  let B' := {w | radius p hp.1 s n w≤δ}
  let C' := {w | ∃ v : F,‖v‖≤M ∧
      ε/2≤|fixedContrast p e s n w v-⟪regularScore p e s n w,v⟫+
        ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (freeInformation p e) v,v⟫/2|}
  let D := {w | ∃ u : ℝ,∃ q : V,|u|≤U/rate p n ∧ q∈positiveDomain ∧
      ‖q-p‖≤M/sqrt (n:ℝ) ∧
      (∀ i : Fin n,s.obs i w/W≤s.obs i w+u) ∧
      ε/2≤|mixedContrast (fun i : Fin n ↦ s.obs i w) p q u|}
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr (GenBetaEdge.edge hp.1).1.distance_pos
  have hsub : {w | ∃ z∈Metric.closedBall (oracle p hp.1 e s n w) (radius p hp.1 s n w),
      ε≤|jointContrast p e (rate p) s n w z-separated p e (rate p) s n w z|} ≤ᵐ[P] ((A∪B')∪C')∪D := by
    filter_upwards [hpos] with w hw
    rintro ⟨z,hz,herr⟩
    by_contra hbad
    have ho : ‖oracle p hp.1 e s n w‖≤R := le_of_not_gt fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
    have hrad : δ<radius p hp.1 s n w := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
    have hnorm := window_norm hp.1 e s ho hz
    have hz1 : |z.1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hnorm)
    have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hnorm)
    let u := z.1/rate p n
    let q := scaledNuisance p e n z.2
    have hu : |u|≤M/rate p n := by unfold u; rw [abs_div,abs_of_pos hr0]; gcongr
    have hu' : |u|≤1/2 := hu.trans ((div_le_iff₀ hr0).mpr (by linarith))
    have hF := window_feasible hp.1 e s hn hr0 (hδ.trans hrad) hz
    have hg (i : Fin n) : δ≤rate p n*(transform (p 0) (s.obs i w)+u) := by
      dsimp [u]
      rw [mul_add,show rate p n*(z.1/rate p n)=z.1 by field_simp [hr0.ne']]
      exact hrad.le.trans (hF.2 i)
    have hgap (i : Fin n) : 0<transform (p 0) (s.obs i w)+u :=
      (div_pos hδ hr0).trans_le ((div_le_iff₀ hr0).mpr (by linarith [hg i]))
    have hW' : 0<1+u := by linarith [neg_abs_le u]
    have hG (i : Fin n) : s.obs i w/W≤s.obs i w-threshold (p 0) u :=
      clearance_ratio hp.1.1 (hw i) hr0 hδ hM.le hu' hu (hg i)
    have hshift : |-threshold (p 0) u|≤U/rate p n := by
      rw [abs_neg]
      apply (threshold_abs_bound hp.1.1 hu').trans
      have H := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hu (by norm_num : (0:ℝ)≤2))
        hp.1.1.le
      exact H.trans_eq (by unfold U; ring)
    have hq := (hNear z.2 hz2).1
    have hqn : ‖q-p‖≤M/sqrt (n:ℝ) := by rw [scaled_norm p e hn]; gcongr
    have hC : |fixedContrast p e s n w z.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2|<ε/2 := by
      apply lt_of_not_ge
      intro h
      apply hbad
      left; right
      exact ⟨z.2,hz2,by unfold GenBetaConditionalFreeFit.quadratic at h; convert h using 2 <;> ring⟩
    have hD' : |mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u)|<ε/2 :=
      lt_of_not_ge fun h ↦ hbad (Or.inr ⟨_,q,hshift,hq,hqn,
        (fun i ↦ by simpa only [← sub_eq_add_neg] using hG i),h⟩)
    rw [contrast_factorization hp.1 e (rate p) s n w z (fun i ↦ hw i) hW' hgap] at herr
    unfold separated at herr
    have H := abs_add_le (fixedContrast p e s n w z.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2)
      (mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u))
    have he : endpointContrast p (rate p) s n w z.1+fixedContrast p e s n w z.2+
      mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u)-
      (endpointContrast p (rate p) s n w z.1+GenBetaConditionalFreeFit.quadratic p e s n w z.2)=
      fixedContrast p e s n w z.2-GenBetaConditionalFreeFit.quadratic p e s n w z.2+
      mixedContrast (fun i : Fin n ↦ s.obs i w) p q (-threshold (p 0) u) := by ring
    change ε≤|_| at herr
    rw [he] at herr
    linarith [herr.trans H]
  have hP := (measure_mono_ae hsub).trans ((measure_union_le _ _).trans
    (add_le_add ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl))
  have hsum : η/4+η/4+η/4+η/4=η := by
    rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul,← add_one_mul]
    norm_num
    rw [mul_comm (4:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)]
  exact hP.trans_lt (hsum ▸ ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hT hD) H1) H2)

end Asymptotics.GenBetaFreeFractionalJoint
