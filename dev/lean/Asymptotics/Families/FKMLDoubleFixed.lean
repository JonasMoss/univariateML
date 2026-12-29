module

public import Asymptotics.Families.FKMLDoubleSample
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Actual double-critical likelihood with the two shapes held

## Deviations
Issue #142. This theorem assumes tightness of the scaled endpoint
displacements. Only comparison with one feasible trial is needed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
namespace Asymptotics.FKMLDouble

def fixedReport (f : Free) (z : Input) :=
  (bestEnds f z, -endCost z (bestEnds f z))

theorem fixedReport_continuous (f : Free) : Continuous (fixedReport f) := by
  have he := continuous_endpointScore
  have hb := continuous_ends f
  unfold fixedReport endCost criterion
  fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free) {p : ℕ → Ω → V}

/-- The only trial required by the comparison is feasible with high probability. -/
theorem fixed_trial {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let z := scores s i.1 i.2
      let g := bestEnds f z
      g ∈ feasibleEnds s f i.1 i.2 ∧ |localGain s i.1 i.2 g + endCost z g| < ε := by
  apply highProbability_of_bounded (boundedInProbability_of_limit
    ((joint_score s).continuous_comp (continuous_ends f)))
  intro R hR
  filter_upwards [actual_window s f hR hε] with i hw hn
  exact hw _ (fit_spec identityInfo (ends f) (endpointScore (scores s i.1 i.2))).1 hn

/-- Joint limit of the actual gain and the scaled endpoint displacements.
For the location, scale and location-scale models use the corresponding
flags with both shape flags false. -/
theorem fixed_limit (ht : BoundedInProbability P p)
    (hm : ∀ n, AEMeasurable (p n) P)
    (hg : ∀ n, AEMeasurable (fun w ↦ localGain s n w (p n w)) P)
    (hmax : ∀ᶠ i in highProbability P, p i.1 i.2 ∈ ends f ∧
      ∀ y ∈ feasibleEnds s f i.1 i.2, localGain s i.1 i.2 y ≤ localGain s i.1 i.2 (p i.1 i.2)) :
    TendstoInDistribution (fun n w ↦ (p n w,localGain s n w (p n w))) atTop
      (fixedReport f) (fun _ ↦ P) law := by
  refine limit_of_sub_tendstoInMeasure ((joint_score s).continuous_comp (fixedReport_continuous f))
    (fun n ↦ (hm n).prodMk (hg n)) ?_
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices ∀ᶠ i in highProbability P,
      ‖(p i.1 i.2,localGain s i.1 i.2 (p i.1 i.2)) - fixedReport f (scores s i.1 i.2)‖ < δ by
    simpa only [sub_zero,not_lt,Function.comp_apply] using highProbability_iff.mp this
  apply highProbability_of_bounded ht
  intro R hR
  let ε := min δ (δ^2/4)
  have hε : 0 < ε := lt_min hδ (by positivity)
  filter_upwards [actual_window s f hR hε,fixed_trial s f hε,hmax] with i hw hg' hm' hn
  let x := p i.1 i.2
  let z := scores s i.1 i.2
  let g := bestEnds f z
  let L := localGain s i.1 i.2
  have hx : |L x + endCost z x| < ε := (hw x hm'.1 hn).2
  have hu : |L g + endCost z g| < ε := hg'.2
  have ha : L g ≤ L x := hm'.2 g hg'.1
  have hb : 1/2 * ‖x-g‖^2 ≤ endCost z x - endCost z g :=
    fit_growth identityInfo (ends f) (endpointScore z) x hm'.1
  have he : ε ≤ δ^2/4 := min_le_right _ _
  have hd : ε ≤ δ := min_le_left _ _
  change ‖(x,L x) - (g,-endCost z g)‖ < δ
  rw [Prod.norm_def,max_lt_iff,Prod.fst_sub,Prod.snd_sub,norm_eq_abs,sub_neg_eq_add]
  constructor
  · nlinarith only [hb,ha,(abs_lt.mp hu).1,(abs_lt.mp hx).2,he,hδ]
  · rw [abs_lt]
    constructor <;> linarith only [hb,ha,(abs_lt.mp hu).1,(abs_lt.mp hx).2,hd,sq_nonneg ‖x-g‖]

end Asymptotics.FKMLDouble
