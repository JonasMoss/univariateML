module

public import Asymptotics.Families.FKMLTransitionNear
import Mathlib.Tactic

set_option linter.style.header false

/-! # Physical likelihood lower bound at the separated optimum

Issue #142. All hold patterns with at least two free parameters.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)

theorem shape_on_budget {R : ℝ} (hR : 0 < R) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      ∀ p : Coordinates, p ∈ feasible s (shapes t f) t i.1 i.2 → ‖p‖ ≤ R →
      ‖(scores s t i.1 i.2).2‖ ≤ R → endCost s t i.1 i.2 p.1.1 p.1.2 ≤ R →
      |shapeGain s c t i.1 i.2 (fitted ht hf i.1 p) +
        criterion (information t) (scores s t i.1 i.2).2 p.2| < ε := by
  have hε : 0 < ε/4 := by positivity
  let a := ε/4/(R+1)
  have ha : 0 < a := by unfold a; positivity
  have hb : 0 < a/(R+1) := by positivity
  obtain ⟨A,hA,d,hd,hw⟩ := path_gain s (show t ∈ Range from ⟨ht.1.le,ht.2⟩) hb
  obtain ⟨b,hb',hu⟩ := Metric.uniformContinuousOn_iff.mp
    ((isCompact_closedBall (0 : V × V) (R+1)).uniformContinuousOn_of_continuous
      (continuous_criterion (information t)).continuousOn) _ hε
  filter_upwards [hw,highProbability_atTop P (near_window s ht hf hR hd hA ha),
    highProbability_atTop P (trial_window ht hf R (lt_min hb' one_pos)),
    highProbability_atTop P (eventually_gt_atTop 1)]
    with i hi hn hy hn' p hp hR' hs hg
  let q := fitted ht hf i.1 p
  let x := shapeShift c t i.1 q
  let z := (scores s t i.1 i.2).2
  obtain ⟨hl,hq,hcost⟩ := hn i.2 p hp hR' hg
  obtain ⟨_,_,heq,hv⟩ := hy p hp.2 hR'
  have hx : q.1 = (fixedChart t i.1 p).1 := heq
  obtain ⟨h1,h2⟩ := trial_gaps_pos s hn' hp hx
  have hu' := hi q hq hl (supported_trial s ht hn' hp hx) h1 h2
  change ‖x-p.2‖ < min b 1 at hv
  have hp' := (norm_snd_le p).trans hR'
  have hx' : ‖x‖ ≤ R+1 := by
    linarith only [norm_sub_norm_le x p.2,(lt_min_iff.mp hv).2,hp']
  have hm (v : V) (hv : ‖v‖ ≤ R+1) : (z,v) ∈ Metric.closedBall (0 : V × V) (R+1) := by
    rw [Metric.mem_closedBall,dist_zero_right,Prod.norm_def]
    exact max_le (hs.trans (by linarith)) hv
  have H := hu _ (hm x hx') _ (hm p.2 (by linarith)) (by
    simpa [Prod.dist_eq,dist_eq_norm] using (lt_min_iff.mp hv).1)
  rw [Real.dist_eq] at H
  change |criterion (information t) z x - criterion (information t) z p.2| < ε/4 at H
  have hy' : a/(R+1)*‖x‖ ≤ a := (mul_le_mul_of_nonneg_left hx' hb.le).trans_eq
    (div_mul_cancel₀ _ (by positivity))
  have hsum : (costError s t A i.1 i.2 q + a/(R+1)*‖x‖)*‖x‖ ≤ ε/2 := by
    apply (mul_le_mul (add_le_add hcost hy') hx' (norm_nonneg _) (by positivity)).trans_eq
    unfold a
    field_simp
    ring
  have hlow : |shapeGain s c t i.1 i.2 q + criterion (information t) z x| ≤ ε/2 := by
    rw [criterion,← neg_sub,← sub_eq_add_neg]
    exact hu'.trans hsum
  change |shapeGain s c t i.1 i.2 q + criterion (information t) z p.2| < ε
  rw [abs_lt]
  constructor <;> linarith only [abs_lt.mp H,abs_le.mp hlow,he]

theorem shape_window {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let p := optimum s ht (shapes t f) i.1 i.2
      |shapeGain s c t i.1 i.2 (fitted ht hf i.1 p) +
        criterion (information t) (scores s t i.1 i.2).2 p.2| < ε := by
  apply bounded_optimum s ht (shapes t f)
  intro R hR
  filter_upwards [shape_on_budget s ht hf hR he] with i hi p hp hb hs hc
  exact hi p hp hb hs hc

omit [IsProbabilityMeasure P] in
theorem actualFixed_eq (t : ℝ) (n : ℕ) (w : Ω) (p : Coordinates) :
    (∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) (fixedChart t n p))) =
      baseline s t n w + actualFixed s t n w p.1.1 p.1.2 := by
  have hi (x : ℝ) (a : Chart) : densityAt c t (inside x) a = densityAt c t x a := by
    have hr : inside (inside x) = inside x := ite_eq_left (inside_mem _)
    simp only [densityAt,hr]
  simp only [baseline,actualFixed,fixedGain,fixedChart,hi,Finset.sum_sub_distrib,add_sub_cancel]

theorem lower_bound : LowerBound s ht hf := by
  intro ε he
  apply bounded_optimum s ht (shapes t f)
  intro R _
  filter_upwards [fixed_window s ht (shapes t f) (half_pos he),
    shape_window s ht hf (half_pos he),highProbability_atTop P (trial_window ht hf R one_pos),
    highProbability_atTop P (eventually_gt_atTop 1)] with i h1 h2 hw hn p hp hb _ _
  let q := fitted ht hf i.1 p
  have heq : logTotal s t i.1 i.2 (trial ht hf i.1 p) =
      ↑(baseline s t i.1 i.2 + actualFixed s t i.1 i.2 p.1.1 p.1.2 +
        shapeGain s c t i.1 i.2 q) := by
    have hu := (trial_likelihood s ht hf hn hp (hw p hp.2 hb).1).2
    rw [actualFixed_eq] at hu
    exact hu
  change (↑(baseline s t i.1 i.2 + value s t i.1 i.2 p - ε) : EReal) ≤ _
  rw [heq,EReal.coe_le_coe_iff]
  change |actualFixed s t i.1 i.2 p.1.1 p.1.2 - fixedValue s t i.1 i.2 p.1.1 p.1.2| < ε/2 at h1
  change |shapeGain s c t i.1 i.2 q + criterion (information t) (scores s t i.1 i.2).2 p.2| < ε/2 at h2
  change baseline s t i.1 i.2 + (fixedValue s t i.1 i.2 p.1.1 p.1.2 -
    criterion (information t) (scores s t i.1 i.2).2 p.2) - ε ≤ _
  linarith only [(abs_lt.mp h1).1,(abs_lt.mp h2).1]

/-- Only the likelihood upper bound at the maximizing fit remains. -/
theorem limit_of_upper {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hu : UpperBound s ht hf Q) :
    TendstoInDistribution (fun n w ↦ physicalCoords t n (Q n w)) atTop
      (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
      (fun _ ↦ P) (experiment t) :=
  limit_of_bounds s ht hf hm h (lower_bound s ht hf) hu

end Asymptotics.FKMLTransition
