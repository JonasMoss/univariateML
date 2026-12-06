module
public import Asymptotics.Families.LeftEWLayerCondition
public import Asymptotics.Families.LeftLayerJoint

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerJoint
open LeftLayerKernel LayerKernel
variable [LayerKernel]
open Twopiece4GedRaceConvergence Twopiece4GedProfilePath Twopiece4ExponentialRace
open Twopiece4GedPathLaw Twopiece4UniformSoftmin LeftEWLayerLaw LeftEWLayerSample
open LeftEWLayerProcess LeftLayerJoint LeftGammaJointRace

variable {d R S : ℝ}
local notation "T" => Window d R S

theorem splice_limit (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ LeftEWLayerLaw.racePath d R S hd n (splice n w)) atTop
      (𝓝 (limitPath d R S hd hR hS (even w))) := by
  have hgood : ∀ᵐ w ∂stdExpSpace,(headTail (even w)).1∈goodTail :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ (headTail x).1∈goodTail) even_meas.aemeasurable
      (by rw [even_law]; exact tail_good)
  have hC : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ LeftEWLayerLaw.racePath d R S hd n (even w)) atTop
      (𝓝 (limitPath d R S hd hR hS (even w))) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ Tendsto (fun n ↦ LeftEWLayerLaw.racePath d R S hd n x) atTop
      (𝓝 (limitPath d R S hd hR hS x))) even_meas.aemeasurable (by rw [even_law]; exact coupled_limit hd hR hS)
  filter_upwards [raw_positive,hgood,hC] with w hw hg hc
  apply hc.congr_dist
  rw [Metric.tendsto_nhds]
  intro ε hε
  have hvan := ((splice_tail_vanishes hR w hw hg).const_mul (2*exp S*(1+R)))
  rw [mul_zero] at hvan
  filter_upwards [sqrt_tends.eventually (eventually_ge_atTop 2),eventually_gt_atTop (0:ℕ),
    hvan.eventually (Iio_mem_nhds (half_pos hε))] with n hk hn hb
  rw [Real.dist_eq,sub_zero,abs_of_nonneg dist_nonneg,dist_comm,dist_eq_norm]
  apply lt_of_le_of_lt _ (half_lt_self hε)
  rw [ContinuousMap.norm_le _ (half_pos hε).le]
  intro p
  have hx : ∀ j,0<even w j := fun j ↦ hw _
  have hy : ∀ j,0<splice n w j := by intro j; unfold splice even odd; split <;> apply hw
  let q : ℝ×ℝ := (p.1,p.2)
  have hq : q∈Icc 0 R ×ˢ Icc 0 S := ⟨⟨hd.le.trans p.1.prop.1,p.1.prop.2⟩,p.2.prop⟩
  have hq0 : 0<q.1 := hd.trans_le p.1.prop.1
  rw [ContinuousMap.sub_apply,Real.norm_eq_abs]
  simp only [LeftEWLayerLaw.racePath,LeftEWLayerLaw.markPath,dite_eq_left hn,ContinuousMap.coe_mk]
  change |markGain hn (arrivals n (1/(n:ℝ)) (fun i ↦ splice n w i.val)) 1 q-
    markGain hn (arrivals n (1/(n:ℝ)) (fun i ↦ even w i.val)) 1 q|≤ε/2
  rw [markGain_race hn _ hy _ _ hq0,markGain_race hn _ hx _ _ hq0]
  unfold raceGain
  have he : (1*q.1*q.2-loss (exp q.2)-LeftLayerRace.transformedTail loss n (splice n w) q+
      (1*q.1/n)*(err (exp q.2)+LeftLayerRace.transformedTail err n (splice n w) q))-
      (1*q.1*q.2-loss (exp q.2)-LeftLayerRace.transformedTail loss n (even w) q+
      (1*q.1/n)*(err (exp q.2)+LeftLayerRace.transformedTail err n (even w) q))=
      -(LeftLayerRace.transformedTail loss n (splice n w) q-LeftLayerRace.transformedTail loss n (even w) q)+
      (q.1/n)*(LeftLayerRace.transformedTail err n (splice n w) q-LeftLayerRace.transformedTail err n (even w) q) := by ring
  rw [he]
  apply (abs_add_le _ _).trans
  rw [abs_neg,abs_mul,abs_of_nonneg (div_nonneg hq.1.1 (Nat.cast_nonneg n))]
  have hL := transformed_splice_diff zero_le_one (fun u hu ↦ by rw [one_mul]; exact loss_norm u hu) hR w hw hk q hq
  have hE := transformed_splice_diff zero_le_one (fun u hu ↦ by rw [one_mul]; exact err_norm u hu) hR w hw hk q hq
  have hnR : (1:ℝ)≤n := by exact_mod_cast hn
  have hR' : q.1/n≤R := (div_le_self hq.1.1 hnR).trans hq.1.2
  have hR'' : 0≤q.1/n := div_nonneg hq.1.1 (Nat.cast_nonneg n)
  have H := mul_le_mul hR' hE (abs_nonneg _) hR.le
  linarith only [hL,H,hb.le]

noncomputable def markFirst {n : ℕ} (x : Fin n→ℝ) : ℝ :=
  if hn : 0<n then first hn x else 0

theorem markFirst_meas (n : ℕ) : Measurable (markFirst (n:=n)) := by
  by_cases hn : 0<n
  · have h : markFirst (n:=n)=first hn := by funext x; simp [markFirst,hn]
    rw [h]; exact (first_continuous hn).measurable
  · have h : markFirst (n:=n)=(fun _ ↦ (0:ℝ)) := by funext x; simp [markFirst,hn]
    rw [h]; exact measurable_const

theorem markFirst_perm {n : ℕ} (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    markFirst (x ∘ e)=markFirst x := by
  by_cases hn : 0<n
  · simp [markFirst,hn,first_perm]
  · simp [markFirst,hn]

noncomputable def raceJointPath (hd : 0<d) (n : ℕ) (x : ℕ→ℝ) :=
  (LeftEWLayerLaw.racePath d R S hd n x,x 0)

noncomputable def limitJointPath (hd : 0<d) (hR : 0<R) (hS : 0≤S) (x : ℕ→ℝ) :=
  (limitPath d R S hd hR hS x,x 0)

theorem raceJointPath_meas (hd : 0<d) (n : ℕ) : Measurable (raceJointPath (R:=R) (S:=S) hd n) :=
  (LeftEWLayerLaw.racePath_measurable d R S hd n).prodMk (measurable_pi_apply 0)

theorem limitJointPath_meas (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    Measurable (limitJointPath hd hR hS) :=
  (limitPath_measurable d R S hd hR hS).prodMk (measurable_pi_apply 0)

theorem splice_joint_limit (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInDistribution (fun n w ↦ (raceJointPath (R:=R) (S:=S) hd n (splice n w),bulk n (splice n w)))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (limitJointPath hd hR hS z.1,z.2)) (fun _ ↦ stdExpSpace) LeftLayerJoint.jointLaw := by
  apply splice_joint_of _ _ (raceJointPath_meas hd) (limitJointPath_meas hd hR hS)
  filter_upwards [splice_limit hd hR hS] with w hw
  exact hw.prodMk_nhds (tendsto_const_nhds.congr' (by
    filter_upwards [sqrt_tends.eventually (eventually_gt_atTop 0)] with n hn
    simp [splice,hn]))

noncomputable def markJoint (hd : 0<d) (n : ℕ) (x : Fin n→ℝ) :=
  ((LeftEWLayerLaw.markPath d R S hd n x,markFirst x),markBulk x)

theorem markJoint_meas (hd : 0<d) (n : ℕ) : Measurable (markJoint (R:=R) (S:=S) hd n) :=
  ((LeftEWLayerLaw.markPath_measurable d R S hd n).prodMk (markFirst_meas n)).prodMk (markBulk_meas n)

theorem race_joint_law (hd : 0<d) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,bulk n w))=
      (product n (1/(n:ℝ))).map (markJoint (R:=R) (S:=S) hd n) := by
  let f (x : Fin n→ℝ) := markJoint (R:=R) (S:=S) hd n (arrivals n (1/(n:ℝ)) x)
  have hf : Measurable f := (markJoint_meas hd n).comp (arrivals_measurable n _)
  have hp : Measurable (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have he : (fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,bulk n w)) =ᵐ[stdExpSpace]
      f ∘ (fun w i ↦ w i.val) := by
    filter_upwards [raw_positive] with w hw
    refine Prod.ext (Prod.ext rfl ?_) (markBulk_arrival hn w).symm
    simp only [raceJointPath,f,Function.comp_apply,markJoint,markFirst,dite_eq_left hn]
    exact (first_race hn w hw).symm
  rw [Measure.map_congr he,← Measure.map_map hf hp,prefix_law]
  ext A hA
  rw [Measure.map_apply hf hA,Measure.map_apply (markJoint_meas hd n) hA]
  let path := markJoint (R:=R) (S:=S) hd n
  let F (x : Fin n→ℝ) := (path ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hF : Measurable F := measurable_const.indicator ((markJoint_meas hd n) hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    have he : path (x ∘ e)=path x :=
      Prod.ext (Prod.ext (LeftEWLayerLaw.markPath_perm d R S hd n x e) (markFirst_perm e x)) (markBulk_perm e x)
    have hmem : (x ∘ e)∈path ⁻¹' A ↔ x∈path ⁻¹' A := by
      change path (x ∘ e)∈A ↔ path x∈A
      rw [he]
    by_cases hx : x∈path ⁻¹' A
    · unfold F; rw [indicator_of_mem hx,indicator_of_mem (hmem.mpr hx)]; rfl
    · unfold F; rw [indicator_of_notMem hx,indicator_of_notMem (fun h ↦ hx (hmem.mp h))]
  have H := arrivals_lintegral n (show 0<1/(n:ℝ) by positivity) F hF hsym
  have he : (fun x ↦ F (arrivals n (1/(n:ℝ)) x))=
      (f ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) := by funext x; rfl
  rw [he,lintegral_indicator_one (hf hA)] at H
  rw [show F=(path ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) by rfl,
    lintegral_indicator_one ((markJoint_meas hd n) hA)] at H
  exact H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def sampleJoint (hd : 0<d) (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) :=
  markJoint (R:=R) (S:=S) hd n (LeftGammaRace.marks s n w)

theorem sample_joint_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInDistribution (sampleJoint hd s) atTop (fun z : (ℕ→ℝ)×ℝ ↦ (limitJointPath hd hR hS z.1,z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  have h := splice_joint_limit hd hR hS
  refine ⟨fun n ↦ (markJoint_meas hd n).comp_aemeasurable (LeftGammaRace.marks_measurable s n),h.aemeasurable_limit,?_⟩
  apply h.tendsto.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map ((fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,bulk n w)) ∘ splice n)=P.map (sampleJoint hd s n)
  rw [← Measure.map_map ((raceJointPath_meas hd n).prodMk (bulk_meas n)) (splice_meas n),
    splice_law,race_joint_law hd hn]
  change _=P.map (markJoint (R:=R) (S:=S) hd n ∘ LeftGammaRace.marks s n)
  rw [← AEMeasurable.map_map_of_aemeasurable (markJoint_meas hd n).aemeasurable (LeftGammaRace.marks_measurable s n),
    LeftGammaRace.marks_law ha s hn]

#print axioms sample_joint_limit
#print axioms splice_joint_limit
end Asymptotics.LeftEWLayerJoint
