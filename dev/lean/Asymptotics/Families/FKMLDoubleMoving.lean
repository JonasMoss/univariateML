module

public import Asymptotics.Families.FKMLDoubleTrial
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood comparison for simultaneous double-critical trials

## Deviations
Issue #142. The shape-score error is retained explicitly. The remaining
terms are uniform over every bounded set of allowed directions.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) (f : Free) {n : ℕ} {w : Ω} {p : V × V}

def fitted (n : ℕ) (p : V × V) := toChart c c (trial f n p)
def shift (n : ℕ) (p : V × V) := shapeShift c c n (fitted f n p)
def movingGain (n : ℕ) (w : Ω) (p : V × V) :=
  localGain s n w p.1 + shapeGain s c c n w (fitted f n p)

def OnSupport (n : ℕ) (w : Ω) (z : Chart) :=
  ∀ j < n, distance c c (s.obs j w) z ∈ Ioo 0 (spanUnits c c z)

private theorem finite_sum {z : Chart} (hs : OnSupport s n w z) :
    likelihood s c c n w z = ↑(∑ j ∈ Finset.range n, log (densityAt c c (s.obs j w) z)) := by
  unfold likelihood extendedTotal
  refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
  refine Finset.sum_congr rfl fun j hj ↦ ite_eq_right ?_
  have h := hs j (Finset.mem_range.mp hj)
  rw [mem_Ioo,distance] at h
  unfold densityAt
  dsimp only
  rw [ite_eq_left h]
  exact (exp_pos _).ne'

theorem moving_eq (hz : Regular (assemble f (rates n) p)) (hs : Supported s n w p.1) :
    fitted f n p ∈ localSet c c ∧ OnSupport s n w (fitted f n p) ∧
    total s n w (trial f n p) = ↑(baseline s n w + movingGain s f n w p) := by
  let q := trial f n p
  let z := fitted f n p
  have h (i) : scale (assemble f (rates n) p) / width (assemble f (rates n) p) i ∈
      Ioo (0:ℝ) 1 :=
    ⟨div_pos hz.1 (hz.1.trans (hz.2 i)),(div_lt_one (hz.1.trans (hz.2 i))).mpr (hz.2 i)⟩
  have hl : q.2.1 ∈ Ioo (0:ℝ) 1 := h 0
  have hr : q.2.2 ∈ Ioo (0:ℝ) 1 := h 1
  have hL : 0 < spanUnits c c z := by
    have ha := hl.1
    have hb := hr.1
    have hd : 0 < q.1.2 := hz.1
    change 0 < spanUnits c c (toChart c c q)
    norm_num [spanUnits,toChart]
    linarith [div_pos hd ha,div_pos hd hb]
  have hm : z ∈ localSet c c := ⟨hl,hr,hL⟩
  have he : z.1 = (trialChart n p.1).1 := trial_ends f hz
  have ht : OnSupport s n w z := by
    intro j hj
    simpa only [distance,spanUnits,he] using
      (show distance c c (s.obs j w) (trialChart n p.1) ∈
        Ioo 0 (spanUnits c c (trialChart n p.1)) from hs j hj)
  refine ⟨hm,ht,?_⟩
  have hu : total s n w q = likelihood s c c n w z := by
    rw [← likelihood_fromChart s hm]
    unfold z fitted
    rw [fromChart_toChart half_mem.1 half_mem.1 hl.1 hr.1]
    rfl
  have hx : shapePath c c z 0 = trialChart n p.1 := by
    simp [shapePath,he,trialChart]
  change total s n w q = ↑(baseline s n w + (localGain s n w p.1 + shapeGain s c c n w z))
  rw [hu,finite_sum s ht,shapeGain,hx,baseline,localGain,actual]
  simp only [fixedGain,Finset.sum_sub_distrib]
  have hi (x : ℝ) (a : Chart) : densityAt c c (inside x) a = densityAt c c x a := by
    have hr : inside (inside x) = inside x := ite_eq_left (inside_mem _)
    simp only [densityAt,hr]
  simp only [hi,trialChart]
  congr 1
  ring

def ScoreBound (n : ℕ) (w : Ω) (p : V × V) (δ : ℝ) : Prop :=
  ∀ x ∈ Icc (0:ℝ) 1,
    ‖(√(n:ℝ))⁻¹ • vec (∑ j ∈ Finset.range n,
      fittedScore c c (shapePath c c (fitted f n p) x) (s.obs j w)) -
      ((scores s n w).2.2 - x • J (shift f n p))‖ ≤ δ

variable [IsProbabilityMeasure P]

/-- On a single event, every bounded trial respects the holds and has
finite likelihood. Only the shape score error enters the comparison. -/
theorem moving_window {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ p ∈ admissible f, ‖p‖ ≤ R →
      let z := scores s i.1 i.2
      let x := shift f i.1 p
      trial f i.1 p ∈ heldSet f ∧ ‖x-p.2‖ < ε ∧
      total s i.1 i.2 (trial f i.1 p) =
        ↑(baseline s i.1 i.2 + movingGain s f i.1 i.2 p) ∧
      ∀ δ : ℝ, ScoreBound s f i.1 i.2 p δ →
        |movingGain s f i.1 i.2 p + endCost z p.1 + criterion J z.2.2 x| < ε + δ*‖x‖ := by
  filter_upwards [actual_window s f hR hε,highProbability_atTop P (trial_window f R hε),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hw ht hn p hp hb
  obtain ⟨hz,hq,_,hx⟩ := ht p hp hb
  obtain ⟨he,hu⟩ := hw p.1 hp.1 ((norm_fst_le p).trans hb)
  have hm : p.1 ∈ ends (fixedFlags true true) := full_ends (Or.inl ⟨rfl,rfl⟩) _
  have hs := (supported_iff s hn hm).mpr ⟨hm,he.2⟩
  obtain ⟨ha,hb',hc⟩ := moving_eq s f hz hs
  refine ⟨hq,hx,hc,?_⟩
  intro δ hd
  have hg := shape_gain_taylor s half_mem.1 half_mem.1 ha hb' (by omega)
    (Z := (scores s i.1 i.2).2.2) (ε := δ) hd
  change |shapeGain s c c i.1 i.2 (fitted f i.1 p) -
    (⟪(scores s i.1 i.2).2.2,shift f i.1 p⟫ -
    ⟪J (shift f i.1 p),shift f i.1 p⟫ / 2)| ≤ δ * ‖shift f i.1 p‖ at hg
  unfold movingGain criterion
  rw [abs_lt]
  constructor <;> linarith only [abs_lt.mp hu,abs_le.mp hg]

end Asymptotics.FKMLDouble
