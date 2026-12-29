module

public import Asymptotics.Families.FKMLDoublePenalty
import all Asymptotics.Families.FKMLDoubleMoving
import all Asymptotics.Families.FKMLDoubleMLE
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood comparison at the double-critical global maximizer

## Deviations
Issue #142. The comparison uses only consistency, with no preliminary
rate or lower bound on fitted gaps.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free) (Q : ℕ → Ω → Chart)

def CompetitiveFit (n : ℕ) (w : Ω) (z : Chart) : Prop :=
  (∀ j < n, 0 < (leftGaps s c c).obs j w + z.1.1) ∧
  (∀ j < n, 0 < (rightGaps s c c).obs j w + z.1.2) ∧
  0 ≤ actual s n w z.1.1 z.1.2 + shapeGain s c c n w z

omit [IsProbabilityMeasure P] in
private theorem competitive_of_local {n : ℕ} {w : Ω} {q : Chart}
    (hz : toChart c c q ∈ localSet c c)
    (hc : total s n w (trueParam c c) ≤ total s n w q) :
    CompetitiveFit s n w (toChart c c q) := by
  let z := toChart c c q
  have he : total s n w q = likelihood s c c n w z := by
    rw [← likelihood_fromChart s hz,
      fromChart_toChart (q:=q) half_mem.1 half_mem.1 hz.1.1 hz.2.1.1]
    rfl
  rw [to_local s (true_mem true true),toChart_true half_mem.1 half_mem.1,he] at hc
  have hs := supported half_mem.1 half_mem.1 s hc
  refine ⟨fun j hj ↦ (hs j hj).1,?_,?_⟩
  · intro j hj
    let p := inside (s.obs j w)
    have H := Gain.span_eq half_mem.1 half_mem.1 p 0 0
    norm_num [Gain.span] at H
    have hu := (hs j hj).2
    change gap c c p + z.1.1 < 1+c/c+z.1.1+c/c*z.1.2 at hu
    change 0 < gap c c (1-p) + z.1.2
    linarith
  have ht : OnSupport s n w (truth c c) := supported half_mem.1 half_mem.1 s le_rfl
  rw [finite_sum s ht,finite_sum s hs,EReal.coe_le_coe_iff] at hc
  have hi (x : ℝ) (a : Chart) : densityAt c c (inside x) a = densityAt c c x a := by
    have hr : inside (inside x) = inside x := ite_eq_left (inside_mem _)
    simp only [densityAt,hr]
  have hx : shapePath c c z 0 = (z.1,c,c) := by simp [shapePath]
  change 0 ≤ actual s n w z.1.1 z.1.2 + shapeGain s c c n w z
  simp only [actual,fixedGain,shapeGain,hx,hi,Finset.sum_sub_distrib]
  linarith only [hc]

theorem competitive_fit (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, let z := toChart c c (Q i.1 i.2)
      |z.1.1|+|z.1.2| ≤ δ ∧ CompetitiveFit s i.1 i.2 z := by
  have hc := highProbability_tendsto (fit_consistent s f Q hm hf)
  have ht := (continuousAt_toChart half_mem.1 half_mem.1).tendsto.comp hc
  rw [toChart_true half_mem.1 half_mem.1] at ht
  have ha : ∀ᶠ i in highProbability P, total s i.1 i.2 (trueParam c c) ≤
      total s i.1 i.2 (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hf] with w hw
    exact (hw n hn).2 (show trueParam c c ∈ heldSet f from
      ⟨(true_mem true true).1,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩)
  have hl : IsOpen (localSet c c) := (isOpen_Ioo.preimage continuous_snd.fst).inter
    ((isOpen_Ioo.preimage continuous_snd.snd).inter
      (isOpen_lt continuous_const (show Continuous (spanUnits c c) by unfold spanUnits; fun_prop)))
  have hu : truth c c ∈ localSet c c := ⟨half_mem,half_mem,by norm_num [spanUnits,truth]⟩
  have hb : Continuous (fun z : Chart ↦ |z.1.1|+|z.1.2|) := by fun_prop
  filter_upwards [ha,ht.eventually (hl.mem_nhds hu),
    (hb.tendsto _ |>.comp ht).eventually (gt_mem_nhds (by simpa [truth] using hd))]
    with i h hz he
  exact ⟨le_of_lt he,competitive_of_local s hz h⟩

end Asymptotics.FKMLDouble
