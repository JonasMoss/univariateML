module

public import Asymptotics.Families.Disc2BurrPoissonPath
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrJointRace
open Disc2BurrPoissonPath Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4ExponentialRace LeftGammaJointRace

noncomputable def firstMark (n : ℕ) (x : Fin n→ℝ) :=
  if hn : 0<n then Twopiece4GedProfilePath.first hn x else 0

theorem firstMark_meas (n : ℕ) : Measurable (firstMark n) := by
  by_cases hn : 0<n
  · have he : firstMark n=Twopiece4GedProfilePath.first hn := by funext x; simp [firstMark,hn]
    rw [he]; exact (Twopiece4GedProfilePath.first_continuous hn).measurable
  · have he : firstMark n=fun _ ↦ 0 := by funext x; simp [firstMark,hn]
    rw [he]; exact measurable_const

theorem firstMark_perm (n : ℕ) (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    firstMark n (x ∘ e)=firstMark n x := by
  by_cases hn : 0<n <;> simp [firstMark,hn,Twopiece4GedProfilePath.first_perm]

noncomputable def raceMarked (R : ℝ) (n : ℕ) (x : ℕ→ℝ) :=
  (racePathSoft R n x,firstMark n (arrivals n (1/(n:ℝ)) (fun i ↦ x i.val)))

theorem raceMarked_meas (R : ℝ) (n : ℕ) : Measurable (raceMarked R n) :=
  (racePathSoft_measurable R n).prodMk ((firstMark_meas n).comp
    ((arrivals_measurable n _).comp (Measurable.of_eval fun i ↦ measurable_pi_apply i.val)))

noncomputable def limitMarked (R : ℝ) (hR : 0<R) (x : ℕ→ℝ) :=
  (limitPath R hR x,x 0)

theorem limitMarked_meas (R : ℝ) (hR : 0<R) : Measurable (limitMarked R hR) :=
  (limitPath_measurable R hR).prodMk (measurable_pi_apply 0)

theorem splice_marked_limit {R : ℝ} (hR : 0<R) :
    ∀ᵐ x ∂stdExpSpace,Tendsto (fun n ↦ raceMarked R n (splice n x)) atTop
      (𝓝 (limitMarked R hR (even x))) := by
  filter_upwards [splice_path_soft_limit hR,raw_positive] with x hx hpos
  apply hx.prodMk_nhds
  refine tendsto_const_nhds.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ),sqrt_tends.eventually (eventually_gt_atTop (0:ℕ))] with n hn hk
  have hsp : ∀ j,0<splice n x j := by intro j; unfold splice even odd; split <;> apply hpos
  change even x 0=firstMark n (arrivals n (1/(n:ℝ)) (fun j ↦ splice n x j.val))
  unfold firstMark
  rw [dif_pos hn,Twopiece4GedProfilePath.first_race hn _ hsp]
  simp [splice,hk]

noncomputable def jointLaw : Measure ((ℕ→ℝ)×ℝ) := stdExpSpace.prod (gaussianReal 0 1)
instance : IsProbabilityMeasure jointLaw := by unfold jointLaw; infer_instance

noncomputable def target (R : ℝ) (hR : 0<R) (z : (ℕ→ℝ)×ℝ) :=
  (limitMarked R hR z.1,z.2)

theorem target_meas (R : ℝ) (hR : 0<R) : Measurable (target R hR) :=
  ((limitMarked_meas R hR).comp measurable_fst).prodMk measurable_snd

theorem splice_joint {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (fun n w ↦ (raceMarked R n (splice n w),bulk n (splice n w)))
      atTop (target R hR) (fun _ ↦ stdExpSpace) jointLaw := by
  let A (w : ℕ→ℝ) := limitMarked R hR (even w)
  let B (n : ℕ) (w : ℕ→ℝ) := bulk n (odd w)
  have hA : Measurable A := (limitMarked_meas R hR).comp even_meas
  have hB (n : ℕ) : Measurable (B n) := (bulk_meas n).comp odd_meas
  have hAlaw : stdExpSpace.map A=stdExpSpace.map (limitMarked R hR) := by
    unfold A
    change stdExpSpace.map (limitMarked R hR ∘ even)=_
    rw [← Measure.map_map (limitMarked_meas R hR) even_meas,
      even_law]
  have hBlaw (n : ℕ) : stdExpSpace.map (B n)=stdExpSpace.map (bulk n) := by
    change stdExpSpace.map (bulk n ∘ odd)=_
    rw [← Measure.map_map (bulk_meas n) odd_meas,odd_law]
  have hAB (n : ℕ) : stdExpSpace.map (fun w ↦ (A w,B n w))=
      (stdExpSpace.map (limitMarked R hR)).prod (stdExpSpace.map (bulk n)) := by
    let f := limitMarked R hR
    have hf : Measurable f := limitMarked_meas R hR
    change stdExpSpace.map ((Prod.map f (bulk n)) ∘ (fun w ↦ (even w,odd w)))=_
    rw [← Measure.map_map (hf.prodMap (bulk_meas n)) (even_meas.prodMk odd_meas),
      even_odd_law,← Measure.map_prod_map _ _ hf (bulk_meas n)]
  have hT : jointLaw.map (target R hR)=(stdExpSpace.map (limitMarked R hR)).prod (gaussianReal 0 1) := by
    unfold jointLaw target
    change (stdExpSpace.prod (gaussianReal 0 1)).map (Prod.map (limitMarked R hR) id)=_
    rw [← Measure.map_prod_map _ _ (limitMarked_meas R hR) measurable_id,Measure.map_id]
  have hlim : TendstoInDistribution (fun n w ↦ (A w,B n w)) atTop (target R hR)
      (fun _ ↦ stdExpSpace) jointLaw := by
    refine ⟨fun n ↦ (hA.prodMk (hB n)).aemeasurable,(target_meas R hR).aemeasurable,?_⟩
    let Q : ProbabilityMeasure (C(box R,ℝ)×ℝ) :=
      ⟨stdExpSpace.map (limitMarked R hR),(Measure.isProbabilityMeasure_map_iff (limitMarked_meas R hR).aemeasurable).mpr inferInstance⟩
    have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp
      ((tendsto_const_nhds (x:=Q) (f:=atTop)).prodMk_nhds bulk_clt.tendsto)
    have hEq : (⟨jointLaw.map (target R hR),inferInstance⟩ : ProbabilityMeasure ((C(box R,ℝ)×ℝ)×ℝ))=
        ProbabilityMeasure.prod Q (⟨(gaussianReal 0 1).map id,inferInstance⟩ : ProbabilityMeasure ℝ) := by
      apply Subtype.ext
      change jointLaw.map (target R hR)=(stdExpSpace.map (limitMarked R hR)).prod ((gaussianReal 0 1).map id)
      rw [hT,Measure.map_id]
    rw [hEq]
    apply H.congr
    intro n
    apply Subtype.ext
    exact (hAB n).symm
  have hma (n : ℕ) : Measurable (fun w ↦ (raceMarked R n (splice n w),bulk n (splice n w))) :=
    ((raceMarked_meas R n).comp (splice_meas n)).prodMk ((bulk_meas n).comp (splice_meas n))
  apply limit_of_sub_tendstoInMeasure hlim (fun n ↦ (hma n).aemeasurable)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hma n).sub (hA.prodMk (hB n))).aestronglyMeasurable
  filter_upwards [splice_marked_limit hR,splice_bulk_ae] with w hw hb
  have h : Tendsto (fun n ↦ raceMarked R n (splice n w)-A w) atTop (𝓝 (0:(C(box R,ℝ)×ℝ))) := by
    have H := hw.sub (tendsto_const_nhds (x:=A w) (f:=atTop))
    change Tendsto _ _ (𝓝 (A w-A w)) at H
    simpa only [sub_self] using H
  exact h.prodMk_nhds hb

noncomputable def markJoint (R : ℝ) (n : ℕ) (x : Fin n→ℝ) :=
  ((samplePath R n x,firstMark n x),markBulk x)

theorem markJoint_meas (R : ℝ) (n : ℕ) : Measurable (markJoint R n) :=
  ((samplePath_measurable R n).prodMk (firstMark_meas n)).prodMk (markBulk_meas n)

theorem race_joint_law (R : ℝ) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (fun w ↦ (raceMarked R n w,bulk n w))=
      (product n (1/(n:ℝ))).map (markJoint R n) := by
  let f (x : Fin n→ℝ) := markJoint R n (arrivals n (1/(n:ℝ)) x)
  have hf : Measurable f := (markJoint_meas R n).comp (arrivals_measurable n _)
  have hp : Measurable (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have he : (fun w ↦ (raceMarked R n w,bulk n w))=f ∘ (fun w i ↦ w i.val) := by
    funext w
    exact Prod.ext rfl (markBulk_arrival hn w).symm
  rw [he,← Measure.map_map hf hp,prefix_law]
  ext A hA
  rw [Measure.map_apply hf hA,Measure.map_apply (markJoint_meas R n) hA]
  let F (x : Fin n→ℝ) := ((markJoint R n) ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hF : Measurable F := measurable_const.indicator ((markJoint_meas R n) hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    have he : markJoint R n (x ∘ e)=markJoint R n x :=
      Prod.ext (Prod.ext (samplePath_perm R n e x) (firstMark_perm n e x)) (markBulk_perm e x)
    have hmem : (x ∘ e)∈markJoint R n ⁻¹' A ↔ x∈markJoint R n ⁻¹' A := by
      change markJoint R n (x ∘ e)∈A ↔ markJoint R n x∈A
      rw [he]
    by_cases hx : x∈markJoint R n ⁻¹' A
    · unfold F; rw [indicator_of_mem hx,indicator_of_mem (hmem.mpr hx)]; rfl
    · unfold F; rw [indicator_of_notMem hx,indicator_of_notMem (fun h ↦ hx (hmem.mp h))]
  have H := arrivals_lintegral n (show 0<1/(n:ℝ) by positivity) F hF hsym
  have he : (fun x ↦ F (arrivals n (1/(n:ℝ)) x))=
      (f ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) := by funext x; rfl
  rw [he,lintegral_indicator_one (hf hA)] at H
  rw [show F=(markJoint R n ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) by rfl,
    lintegral_indicator_one ((markJoint_meas R n) hA)] at H
  exact H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem sample_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (fun n w ↦ ((samplePath R n (LeftGammaRace.marks s n w),firstMark n (LeftGammaRace.marks s n w)),unitBulk s n w))
      atTop (target R hR) (fun _ ↦ P) jointLaw := by
  refine ⟨fun n ↦ (markJoint_meas R n).comp_aemeasurable (LeftGammaRace.marks_measurable s n),
    (target_meas R hR).aemeasurable,?_⟩
  apply (splice_joint hR).tendsto.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map ((fun w ↦ (raceMarked R n w,bulk n w)) ∘ splice n)=
      P.map (markJoint R n ∘ LeftGammaRace.marks s n)
  rw [← Measure.map_map ((raceMarked_meas R n).prodMk (bulk_meas n)) (splice_meas n),
    splice_law, race_joint_law R hn,
    ← AEMeasurable.map_map_of_aemeasurable (markJoint_meas R n).aemeasurable (LeftGammaRace.marks_measurable s n),
    LeftGammaRace.marks_law ha s hn]


#print axioms sample_joint
end Asymptotics.Disc2BurrJointRace
end
