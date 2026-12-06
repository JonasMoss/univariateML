module
public import Asymptotics.Families.LeftLayerRaceScoreBound

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdRaceJoint
open Twopiece4GedPathLaw Twopiece4UniformSoftmin Twopiece4GedProfilePath Twopiece4ExponentialRace
open LeftEWLayerJoint LeftEWLayerLaw LeftEWLayerSample LeftEWLayerProcess
open LeftLayerSmallSplice LeftLayerRaceScoreBound LeftPGWThresholdHazardScore LeftPGWThresholdHazard LeftPGWThresholdScore LeftPGWThresholdBulk LeftPGWThresholdTruth
open LeftLayerKernel LayerKernel
open PowerLayerExperiment
open LeftPGWThresholdLinear (info_pos)

noncomputable def normRace (a : ℝ) (n : ℕ) (w : ℕ→ℝ) :=
  (sqrt (info a))⁻¹ * raceScore a n w

noncomputable def markScore (a : ℝ) {n : ℕ} (x : Fin n→ℝ) :=
  (sqrt (info a))⁻¹*((sqrt (n:ℝ))⁻¹*∑ i,hScore a (x i/n))

theorem hScore_meas (a : ℝ) : Measurable (hScore a) := by
  unfold hScore
  fun_prop

theorem markScore_meas (a : ℝ) (n : ℕ) : Measurable (markScore a (n:=n)) := by
  unfold markScore
  exact ((Finset.measurable_fun_sum _ fun i _ ↦ (hScore_meas a).comp ((measurable_pi_apply i).div_const _)).const_mul _).const_mul _

theorem markScore_perm (a : ℝ) {n : ℕ} (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    markScore a (x ∘ e)=markScore a x := by
  unfold markScore
  simp only [Function.comp_apply]
  rw [Equiv.sum_comp e (fun i ↦ hScore a (x i/n))]

theorem normRace_meas (a : ℝ) (n : ℕ) : Measurable (normRace a n) := by
  change Measurable (markScore a ∘ arrivals n (1/(n:ℝ)) ∘ (fun w : ℕ→ℝ ↦ fun i : Fin n ↦ w i.val))
  exact (markScore_meas a n).comp ((arrivals_measurable n _).comp (Measurable.of_eval fun i ↦ measurable_pi_apply i.val))

theorem normRace_splice_ae (ha : 0<a) :
    ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ normRace a n (smallSplice n w)-normRace a n (LeftGammaJointRace.odd w)) atTop (𝓝 0) := by
  filter_upwards [score_splice_ae ha] with w hw
  simpa only [normRace,← mul_sub,mul_zero] using hw.const_mul (sqrt (info a))⁻¹

variable [LayerKernel] {d R S : ℝ}
noncomputable def markJointScore (a : ℝ) (hd : 0<d) (n : ℕ) (x : Fin n→ℝ) :=
  ((LeftEWLayerLaw.markPath d R S hd n x,markFirst x),markScore a x)

theorem markJointScore_meas (a : ℝ) (hd : 0<d) (n : ℕ) : Measurable (markJointScore (R:=R) (S:=S) a hd n) :=
  ((LeftEWLayerLaw.markPath_measurable d R S hd n).prodMk (markFirst_meas n)).prodMk (markScore_meas a n)

theorem race_joint_law (a : ℝ) (hd : 0<d) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,normRace a n w))=
      (product n (1/(n:ℝ))).map (markJointScore (R:=R) (S:=S) a hd n) := by
  let f (x : Fin n→ℝ) := markJointScore (R:=R) (S:=S) a hd n (arrivals n (1/(n:ℝ)) x)
  have hf : Measurable f := (markJointScore_meas a hd n).comp (arrivals_measurable n _)
  have hp : Measurable (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have he : (fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,normRace a n w)) =ᵐ[stdExpSpace]
      f ∘ (fun w i ↦ w i.val) := by
    filter_upwards [raw_positive] with w hw
    refine Prod.ext (Prod.ext rfl ?_) rfl
    simp only [raceJointPath,f,Function.comp_apply,markJointScore,markFirst,dite_eq_left hn]
    exact (first_race hn w hw).symm
  rw [Measure.map_congr he,← Measure.map_map hf hp,prefix_law]
  ext A hA
  rw [Measure.map_apply hf hA,Measure.map_apply (markJointScore_meas a hd n) hA]
  let path := markJointScore (R:=R) (S:=S) a hd n
  let F (x : Fin n→ℝ) := (path ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hF : Measurable F := measurable_const.indicator ((markJointScore_meas a hd n) hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    have he : path (x ∘ e)=path x :=
      Prod.ext (Prod.ext (LeftEWLayerLaw.markPath_perm d R S hd n x e) (markFirst_perm e x)) (markScore_perm a e x)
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
    lintegral_indicator_one ((markJointScore_meas a hd n) hA)] at H
  exact H


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def stdSampleScore (s : IIDSample P (conditionalLaw a)) (n : ℕ) (w : Ω) :=
  (sqrt (info a))⁻¹ * ((sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,score a (s.obs i w))

theorem std_sample_clt (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    TendstoInDistribution (stdSampleScore s) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  have H := (sample_score_limit ha s).continuous_comp (show Continuous (fun z : ℝ ↦ (sqrt (info a))⁻¹*z) by fun_prop)
  have he : (gaussianReal 0 (info a).toNNReal).map (fun z : ℝ ↦ (sqrt (info a))⁻¹*z)=gaussianReal 0 1 := by
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    have hinfo := info_pos ha
    have hs := sqrt_pos.mpr hinfo
    simp [Real.toNNReal_of_nonneg,hinfo.le,sq_nonneg]
    exact inv_mul_cancel₀ hinfo.ne'
  have H' : TendstoInDistribution (stdSampleScore s) atTop (fun z : ℝ ↦ (sqrt (info a))⁻¹*z)
      (fun _ ↦ P) (gaussianReal 0 (info a).toNNReal) :=
    H.congr (fun n ↦ ae_of_all _ fun w ↦ rfl) (ae_of_all _ fun _ ↦ rfl)
  refine ⟨H'.forall_aemeasurable,aemeasurable_id,?_⟩
  simpa only [he,Measure.map_id,Function.comp_def,id_eq] using H'.tendsto

theorem marks_score_eq (ha : 0<a) (s : IIDSample P (conditionalLaw a)) {n : ℕ} (hn : 0<n) (w : Ω) :
    markScore a (LeftGammaRace.marks (hazardSample ha s) n w)=stdSampleScore s n w := by
  unfold markScore stdSampleScore
  congr 2
  rw [← Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ score a (s.obs i w))]
  apply Finset.sum_congr rfl
  intro i _
  have he : LeftGammaRace.marks (hazardSample ha s) n w i/n=exp (a*s.obs i.val w)-1 := by
    unfold LeftGammaRace.marks
    rw [hazardSample_obs]
    unfold hazard
    have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    field_simp [hnR,ha.ne']
  rw [he,hScore_eq ha]

noncomputable def sampleJointScore (ha : 0<a) (hd : 0<d) (s : IIDSample P (conditionalLaw a)) (n : ℕ) (w : Ω) :=
  markJointScore (R:=R) (S:=S) a hd n (LeftGammaRace.marks (hazardSample ha s) n w)

theorem sample_race_law (ha : 0<a) (hd : 0<d) (s : IIDSample P (conditionalLaw a)) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,normRace a n w))=
      P.map (sampleJointScore (R:=R) (S:=S) ha hd s n) := by
  rw [race_joint_law a hd hn]
  change _=P.map (markJointScore (R:=R) (S:=S) a hd n ∘ LeftGammaRace.marks (hazardSample ha s) n)
  rw [← AEMeasurable.map_map_of_aemeasurable (markJointScore_meas a hd n).aemeasurable
    (LeftGammaRace.marks_measurable (hazardSample ha s) n),LeftGammaRace.marks_law ha (hazardSample ha s) hn]

theorem normRace_clt {R S : ℝ} (ha : 0<a) (hd : 0<d) (s : IIDSample P (conditionalLaw a)) :
    TendstoInDistribution (normRace a) atTop id (fun _ ↦ stdExpSpace) (gaussianReal 0 1) := by
  refine ⟨fun n ↦ (normRace_meas a n).aemeasurable,aemeasurable_id,?_⟩
  apply (std_sample_clt ha s).tendsto.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change P.map (stdSampleScore s n)=stdExpSpace.map (normRace a n)
  have H := congrArg (fun μ : Measure ((C(Window d R S, ℝ)×ℝ)×ℝ) ↦ μ.map (fun z ↦ z.2)) (sample_race_law (R:=R) (S:=S) ha hd s hn)
  change (stdExpSpace.map (fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,normRace a n w))).map Prod.snd =
    (P.map (markJointScore (R:=R) (S:=S) a hd n ∘ LeftGammaRace.marks (hazardSample ha s) n)).map Prod.snd at H
  -- take the bulk marginal
  rw [Measure.map_map measurable_snd ((raceJointPath_meas hd n).prodMk (normRace_meas a n)),
    AEMeasurable.map_map_of_aemeasurable measurable_snd.aemeasurable
      ((markJointScore_meas a hd n).comp_aemeasurable (LeftGammaRace.marks_measurable (hazardSample ha s) n))] at H
  change stdExpSpace.map (normRace a n)=P.map (fun w ↦ markScore a (LeftGammaRace.marks (hazardSample ha s) n w)) at H
  rw [H]
  apply Measure.map_congr
  exact ae_of_all _ fun w ↦ (marks_score_eq ha s hn w).symm


theorem sample_joint_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInDistribution (sampleJointScore ha hd s) atTop (fun z : (ℕ→ℝ)×ℝ ↦
      (limitJointPath hd hR hS z.1,z.2)) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  have hconv : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ raceJointPath (R:=R) (S:=S) hd n (smallSplice n w)) atTop
      (𝓝 (limitJointPath hd hR hS (LeftGammaJointRace.even w))) := by
    filter_upwards [LeftLayerSmallSplice.splice_limit hd hR hS] with w hw
    exact hw.prodMk_nhds (tendsto_const_nhds.congr' (by
      filter_upwards [prefix_tends.eventually (eventually_gt_atTop 0)] with n hn
      simp [smallSplice,LeftGammaJointRace.splice,show 0<Nat.sqrt (Nat.sqrt n) from hn]))
  have h := LeftLayerSmallJoint.splice_joint_of _ _ (raceJointPath_meas hd) (limitJointPath_meas hd hR hS)
    (normRace a) (normRace_meas a) (normRace_clt (R:=R) (S:=S) ha hd s) (normRace_splice_ae ha) hconv
  refine ⟨fun n ↦ (markJointScore_meas a hd n).comp_aemeasurable (LeftGammaRace.marks_measurable (hazardSample ha s) n),
    h.aemeasurable_limit,?_⟩
  apply h.tendsto.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map ((fun w ↦ (raceJointPath (R:=R) (S:=S) hd n w,normRace a n w)) ∘ smallSplice n)=
    P.map (sampleJointScore ha hd s n)
  rw [← Measure.map_map ((raceJointPath_meas hd n).prodMk (normRace_meas a n)) (small_meas n),
    small_law,sample_race_law ha hd s hn]

#print axioms normRace_clt
#print axioms sample_joint_limit
end Asymptotics.LeftPGWThresholdRaceJoint
