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
      atTop (target R hR) (fun _ ↦ stdExpSpace) jointLaw :=
  split_joint splice_meas (raceMarked_meas R) (limitMarked_meas R hR) bulk_meas
    bulk_clt splice_bulk_ae (splice_marked_limit hR)

noncomputable def markJoint (R : ℝ) (n : ℕ) (x : Fin n→ℝ) :=
  ((samplePath R n x,firstMark n x),markBulk x)

theorem markJoint_meas (R : ℝ) (n : ℕ) : Measurable (markJoint R n) :=
  ((samplePath_measurable R n).prodMk (firstMark_meas n)).prodMk (markBulk_meas n)

theorem race_joint_law (R : ℝ) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (fun w ↦ (raceMarked R n w,bulk n w))=
      (product n (1/(n:ℝ))).map (markJoint R n) := by
  rw [← prefix_race_law (show 0<1/(n:ℝ) by positivity) (markJoint_meas R n) fun e x ↦
    Prod.ext (Prod.ext (samplePath_perm R n e x) (firstMark_perm n e x)) (markBulk_perm e x)]
  congr 1
  funext w
  exact Prod.ext rfl (markBulk_arrival hn w).symm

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
