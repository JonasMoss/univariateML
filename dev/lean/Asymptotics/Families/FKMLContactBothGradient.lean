module

public import Asymptotics.Families.FKMLContactBothInput
public import Asymptotics.Families.FKMLContactFreeBothRaw
public import Asymptotics.Families.FKMLContactLeftFarSum
public import Asymptotics.Families.FKMLContactGapBothDeriv
import all Asymptotics.Families.FKMLContactLeftSpanDeriv
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Analysis.Calculus.Deriv.Prod
import all Asymptotics.Families.FKMLContactProfileClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # The bivariate shape gradient at estimated endpoints, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair trialProb)
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

def jointSum (t : ℝ) (n : ℕ) (w : Ω) (Y a b : ℝ) : Pair :=
  let e := fixedEdge s t n w
  ∑ j ∈ Finset.range n, FKMLJoint.score a b (trialProb
      (1+(1+Y)/t-e) (gap 1 t (s.obs j w)-e) a b)

def jointDeriv (t : ℝ) (n : ℕ) (w : Ω) (Y a b : ℝ) (v : Pair) : Pair :=
  let e := fixedEdge s t n w
  ∑ j ∈ Finset.range n, FKMLJoint.H a b (trialProb
      (1+(1+Y)/t-e) (gap 1 t (s.obs j w)-e) a b) v

open Asymptotics.FKMLJoint in
theorem contact_trial_deriv {a b : ℝ} {d l : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hl : 0 < l) (hd : d ∈ Ioo 0 l) (v : Pair) :
    HasDerivAt (fun x : ℝ ↦ score (a+x*v.1) (b+x*v.2)
      (trialProb l d (a+x*v.1) (b+x*v.2))) (H a b (trialProb l d a b) v) 0 := by
  have ha0 : 0 < a := ha
  have hb0 : 0 < b := hb
  obtain ⟨hp,he⟩ := trial_eq ha0 hb0 hl hd
  have h (c d : ℝ) : HasDerivAt (fun x : ℝ ↦ c+x*d) d 0 := by
    simpa using (((hasDerivAt_id' (0:ℝ)).mul_const d).const_add c)
  have hh := ((h a v.1).prodMk (h b v.2)).prodMk
    (trialProb_deriv ha0 hb0 hl hd hp he v)
  have hx : HasFDerivAt raw (FKMLJoint.D a b (trialProb l d a b))
      ((a+0*v.1,b+0*v.2),trialProb l d (a+0*v.1) (b+0*v.2)) := by
    simpa [FKMLJoint.D] using ((FKMLContact.raw_smooth ha hb hp).differentiableAt one_ne_zero).hasFDerivAt
  exact hx.comp_hasDerivAt (0:ℝ) hh

theorem joint_deriv {n : ℕ} {w : Ω} {Y a b : ℝ} (ht : 0 < t) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hY : openAt s t n w Y)
    (ha : 0 < a) (hb : 0 < b) (v : Pair) :
    HasDerivAt (fun x : ℝ ↦ jointSum s t n w Y (a+x*v.1) (b+x*v.2))
      (jointDeriv s t n w Y a b v) 0 := by
  unfold jointSum jointDeriv
  apply HasDerivAt.fun_sum
  intro j hj
  have hd := (span_data s ht hn hp hY hj).2
  exact contact_trial_deriv ha hb (hd.1.trans hd.2) hd v

variable [IsProbabilityMeasure P]

theorem gradient_zero_at (ht : t ∈ Ico (1/2:ℝ) 1) (Y : ℕ → Ω → ℝ)
    (hfloor : ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2)+Y i.1 i.2)
    (hsmall : ∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      √(i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ δ ∧ √(i.1:ℝ)*|Y i.1 i.2| ≤ δ) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      ‖(√(i.1:ℝ))⁻¹ • jointSum s t i.1 i.2 (Y i.1 i.2) 1 t -
        normalizedScore s (FKMLJoint.score 1 t) i.1 i.2‖ ≤ ε := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (gap_limit s (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩)))
  intro R hR
  obtain ⟨δ,hδ,hs⟩ := left_span_sum s ht (show 0 < R+1 by positivity) he
  obtain ⟨η,hη,hr⟩ := far_span_sum s ht (show 0 < R+1 by positivity) he
  have hu : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hs,hr,hfloor,hu,
    highProbability_atTop P (eventually_gt_atTop 0),
    hsmall _ (lt_min hδ hη)]
    with i hs' hr' hf hp hn hd hb
  have ht0 : 0 < t := by linarith [ht.1]
  let Y := Y i.1 i.2
  have ho : openAt s t i.1 i.2 Y := fun j hj ↦
    lt_of_lt_of_le (rpow_pos_of_pos (by positivity) _) (hf j hj)
  have hl := hs' (edge_bound s hn hb) Y ho (hd.2.trans (min_le_left _ _))
  have hh := hr' (edge_bound s hn hb) Y hf (hd.2.trans (min_le_right _ _))
  rw [Prod.norm_def,max_le_iff]
  simp only [jointSum,normalizedScore,Prod.fst_sub,Prod.snd_sub,Prod.smul_fst,Prod.smul_snd,
    Prod.fst_sum,Prod.snd_sum,smul_eq_mul,norm_eq_abs,FKMLJoint.score]
  refine ⟨?_,hh⟩
  apply le_trans _ hl
  apply le_of_eq
  congr 2
  · congr 1
    apply Finset.sum_congr rfl
    intro j hj
    have hD := (span_data s ht0 hn hp ho hj).2
    exact (J_component ht0 (FKMLJoint.trial_eq one_pos ht0 (hD.1.trans hD.2) hD).1).symm
  unfold normalizedScore
  rw [smul_eq_mul]
  congr 1
  exact Finset.sum_congr rfl fun j _ ↦ (J_component ht0 (hp j)).symm

theorem both_gradient_zero (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      ‖(√(i.1:ℝ))⁻¹ • jointSum s t i.1 i.2 (bothShift t (Q i.1 i.2)) 1 t -
        normalizedScore s (FKMLJoint.score 1 t) i.1 i.2‖ ≤ ε := by
  exact gradient_zero_at s ht (fun n w ↦ bothShift t (Q n w))
    (both_rate s ht hm h hfast hslow hfree).2
    (fun _ ↦ both_root_small s ht hm h hfast hslow hfree) he

end Asymptotics.FKMLContact
