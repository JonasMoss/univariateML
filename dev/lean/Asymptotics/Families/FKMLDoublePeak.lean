module

public import Asymptotics.Families.FKMLDoubleProjection
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global loss for the two constrained critical endpoint criteria

## Deviations
Issue #142. These are the exact centered pole gains in true gap units.
The comparison holds on the full feasible endpoint subspace.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

private theorem ray {D : Set V} {L : V → ℝ} (hc : ConcaveOn ℝ D L)
    {g : V} {δ : ℝ} (hg : g ∈ D) (hδ : 0 < δ)
    (h : ∀ y ∈ D, ‖y - g‖ = δ → δ ^ 2 / 4 ≤ L g - L y)
    {z : V} (hz : z ∈ D) (hd : δ ≤ ‖z - g‖) :
    δ / 4 * ‖z - g‖ ≤ L g - L z := by
  have hp := hδ.trans_le hd
  let a := δ / ‖z - g‖
  have ha : 0 < a := div_pos hδ hp
  have hb : 0 ≤ 1 - a := sub_nonneg.mpr ((div_le_one hp).mpr hd)
  have hab : a + (1 - a) = 1 := by ring
  have he : a * ‖z - g‖ = δ := div_mul_cancel₀ _ hp.ne'
  have hi := hc.2 hz hg ha.le hb hab
  simp only [smul_eq_mul] at hi
  have hu := h _ (hc.1 hz hg ha.le hb hab) (by
    rw [show a • z + (1-a) • g - g = a • (z-g) by module,
      norm_smul,norm_eq_abs,abs_of_pos ha,he])
  apply le_of_mul_le_mul_left _ ha
  rw [← mul_assoc, mul_comm a, mul_assoc, he]
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) (f : Free)

def feasibleEnds (n : ℕ) (w : Ω) : Set V :=
  {e | e ∈ ends f ∧ allowed (leftGaps s (1/2) (1/2)) n w (e 0) ∧
    allowed (rightGaps s (1/2) (1/2)) n w (e 1)}

def poleGain (n : ℕ) (w : Ω) (e : V) :=
  gain (leftGaps s (1/2) (1/2)) n w (e 0) + gain (rightGaps s (1/2) (1/2)) n w (e 1)

def endCost (z : Input) := criterion (ContinuousLinearMap.id ℝ V) (endpointScore z)

private theorem concavity {n : ℕ} {w : Ω} (h : (0:V) ∈ feasibleEnds s f n w) :
    ConcaveOn ℝ (feasibleEnds s f n w) (poleGain s n w) := by
  let A := leftGaps s (1/2) (1/2)
  let B := rightGaps s (1/2) (1/2)
  have hl : ConcaveOn ℝ {v | allowed A n w v} (gain A n w) :=
    contrast_concave _ (fun i hi ↦ by simpa using h.2.1 i hi)
  have hr : ConcaveOn ℝ {v | allowed B n w v} (gain B n w) :=
    contrast_concave _ (fun i hi ↦ by simpa using h.2.2 i hi)
  constructor
  · intro x hx y hy a b ha hb hab
    exact ⟨(ends f).convex hx.1 hy.1 ha hb hab,hl.1 hx.2.1 hy.2.1 ha hb hab,
      hr.1 hx.2.2 hy.2.2 ha hb hab⟩
  intro x hx y hy a b ha hb hab
  have h₁ := hl.2 hx.2.1 hy.2.1 ha hb hab
  have h₂ := hr.2 hx.2.2 hy.2.2 ha hb hab
  simp only [poleGain,A,B,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul] at h₁ h₂ ⊢
  linarith

variable [IsProbabilityMeasure P]

theorem pair_window {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ e ∈ ends f, ‖e‖ ≤ R →
      e ∈ feasibleEnds s f i.1 i.2 ∧
      |poleGain s i.1 i.2 e + endCost (scores s i.1 i.2) e| < ε := by
  filter_upwards [window (leftGaps s (1/2) (1/2)) half_domain hR (half_pos hε),
    window (rightGaps s (1/2) (1/2)) half_domain hR (half_pos hε)] with i hl hr e he hn
  obtain ⟨ha,h₁⟩ := hl (e 0) ((PiLp.norm_apply_le e 0).trans hn)
  obtain ⟨hb,h₂⟩ := hr (e 1) ((PiLp.norm_apply_le e 1).trans hn)
  refine ⟨⟨he,ha,hb⟩,abs_lt.mpr ?_⟩
  simp [poleGain,endCost,criterion,endpointScore,scores,vec,PiLp.inner_apply,
    Fin.sum_univ_two,RCLike.inner_apply]
  rw [← real_inner_self_eq_norm_sq]
  simp only [PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,conj_trivial]
  constructor <;> linarith [abs_lt.mp h₁,abs_lt.mp h₂]

theorem pair_loss {δ ε : ℝ} (hδ : 0 < δ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let z := scores s i.1 i.2
      let g := bestEnds f z
      let L := poleGain s i.1 i.2
      g ∈ feasibleEnds s f i.1 i.2 ∧ |L g + endCost z g| < ε ∧
      ∀ x ∈ feasibleEnds s f i.1 i.2,
        (δ ≤ ‖x-g‖ → δ/4 * ‖x-g‖ - ε ≤ -endCost z g - L x) ∧
        (‖x-g‖ < δ → -ε ≤ -endCost z g - L x) := by
  apply highProbability_of_bounded (boundedInProbability_of_limit
    ((joint_score s).continuous_comp (continuous_ends f)))
  intro R hR
  have hr : 0 < R + δ := by positivity
  filter_upwards [pair_window s f hr (lt_min hε (show 0 < δ^2/8 by positivity))]
    with i hw hg
  let z := scores s i.1 i.2
  let g := bestEnds f z
  let L := poleGain s i.1 i.2
  change ‖g‖ ≤ R at hg
  obtain ⟨hf,hu⟩ := hw g (fit_spec identityInfo (ends f) (endpointScore z)).1 (by linarith)
  have h0 := (hw 0 (ends f).zero_mem (by simpa using hr.le)).1
  have hl : ∀ y ∈ feasibleEnds s f i.1 i.2, ‖y-g‖ ≤ δ →
      L y + endCost z g + ‖y-g‖^2/2 < min ε (δ^2/8) := by
    intro y hy hd
    have hh := (abs_lt.mp (hw y hy.1 (by linarith [norm_sub_norm_le y g])).2).2
    have hq : 1/2 * ‖y-g‖^2 ≤ endCost z y - endCost z g :=
      fit_growth identityInfo (ends f) _ y hy.1
    change L y + endCost z y < _ at hh
    linarith
  have he := lt_min_iff.mp hu
  refine ⟨hf,he.1,fun x hx ↦ ⟨fun hd ↦ ?_,fun hd ↦ ?_⟩⟩
  · have hsep : δ/4 * ‖x-g‖ ≤ L g - L x := by
      refine ray (concavity s f h0) hf hδ ?_ hx hd
      intro y hy hdist
      have hy' := (lt_min_iff.mp (hl y hy hdist.le)).2
      rw [hdist] at hy'
      change δ^2/4 ≤ L g - L y
      change |L g + endCost z g| < _ at hu
      linarith only [hy',(abs_lt.mp (lt_min_iff.mp hu).2).1]
    change δ/4 * ‖x-g‖ - ε ≤ -endCost z g - L x
    have h' : |L g + endCost z g| < ε := he.1
    linarith [(abs_lt.mp h').2]
  change -ε ≤ -endCost z g - L x
  linarith [(lt_min_iff.mp (hl x hx hd.le)).1,sq_nonneg ‖x-g‖]

end Asymptotics.FKMLDouble
