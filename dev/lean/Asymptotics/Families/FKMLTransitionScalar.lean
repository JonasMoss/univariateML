module

public import Asymptotics.Families.FKMLTransitionLine
public import Asymptotics.Families.FKMLTransitionTotal
import all Asymptotics.Edge.FractionalLogTail
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Reduction to the active endpoint, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1)

namespace Single
variable (k : Single)

def peakData (p : Peaks) := if k.slow then p.2.1 else p.1

def admissible (t : ℝ) (n : ℕ) (w : Ω) (x : ℝ) : Prop :=
  if k.slow then FKMLCritical.allowed (leftGaps s c t) n w x
  else x ∈ region t c (rightGaps s c t) n w

def scoreAt (t : ℝ) (n : ℕ) (w : Ω) (x : ℝ) :=
  if k.slow then FKMLCritical.gain (leftGaps s c t) n w x
  else objective t c (rightGaps s c t) n w x

def root (n : ℕ) (w : Ω) := (k.peakData (both s ht n w)).1

omit [IsProbabilityMeasure P] in
theorem root_gain (n : ℕ) (w : Ω) :
    k.scoreAt s t n w (k.root s ht n w) = (k.peakData (both s ht n w)).2 := by
  unfold root scoreAt peakData
  split <;> rfl

omit [IsProbabilityMeasure P] in
theorem root_bound {n : ℕ} {w : Ω} {R : ℝ} (h : DataBound s ht R n w) :
    |k.root s ht n w| ≤ R ∧ |k.scoreAt s t n w (k.root s ht n w)| ≤ R := by
  rw [root_gain]
  have hb : ‖k.peakData (both s ht n w)‖ ≤ R := by
    unfold peakData
    split
    · exact (norm_fst_le _).trans ((norm_snd_le _).trans h.1)
    exact (norm_fst_le _).trans h.1
  exact ⟨(norm_fst_le _).trans hb,(norm_snd_le _).trans hb⟩

omit [IsProbabilityMeasure P] in
theorem active_mem {p : Coordinates} {n : ℕ} {w : Ω}
    (hp : p ∈ feasible s (shapes t k.pair) t n w) :
    k.admissible s t n w (k.active p.1) := by
  unfold admissible active
  split
  · exact hp.1.1
  exact hp.1.2

omit [IsProbabilityMeasure P] in
theorem root_mem {n : ℕ} {w : Ω}
    (hp : optimum s ht (shapes t k.pair) n w ∈ feasible s (shapes t k.pair) t n w) :
    k.admissible s t n w (k.root s ht n w) := by
  unfold root peakData admissible
  split
  · exact hp.1.1
  exact hp.1.2

theorem line_window {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 →
      ∀ x : ℝ, |x| ≤ R → k.admissible s t i.1 i.2 x →
      let p := k.point t i.1 x
      p ∈ feasible s (shapes t k.pair) t i.1 i.2 ∧ ‖p‖ ≤ R ∧
      |fixedValue s t i.1 i.2 p.1.1 p.1.2 - k.scoreAt s t i.1 i.2 x| < ε := by
  let d := min R (ε/2/(2*R))
  have hd : 0 < d := by unfold d; positivity
  have hsmall := (k.coef_zero ht).abs.mul_const R
  rw [abs_zero,zero_mul] at hsmall
  filter_upwards [FKMLCritical.window (leftGaps s c t) (domain_mem ht) hR (half_pos he),
    highProbability_atTop P (hsmall.eventually (ge_mem_nhds hd)),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hw hu hn hb x hx ha
  dsimp only [point,admissible,scoreAt] at ha ⊢
  split at ha <;> rename_i h
  · simp only [h,↓reduceIte]
    refine ⟨⟨⟨ha,?_⟩,Submodule.zero_mem _⟩,?_,?_⟩
    · intro j _
      rw [rate,add_zero]
      exact mul_pos (by positivity) (gap_inside (by linarith [ht.1] : 0 < t)
        half_mem.1 (rev (inside_mem _))).1
    · simpa [Prod.norm_def,norm_eq_abs,hR.le] using hx
    simp [fixedValue,objective,Edge.Window.sampleLog,Edge.Window.logMark,he]
  simp only [h,Bool.false_eq_true,↓reduceIte]
  let y := k.coef t i.1 * x
  have hy : |y| ≤ d := (abs_mul _ _).le.trans
    ((mul_le_mul_of_nonneg_left hx (abs_nonneg _)).trans hu)
  have hy' := hy.trans (min_le_left _ _)
  obtain ⟨hyf,hg⟩ := hw y hy'
  refine ⟨⟨⟨hyf,ha⟩,Submodule.zero_mem _⟩,?_,?_⟩
  · exact max_le (max_le hy' hx) (by simpa using hR.le)
  rw [fixedValue,add_sub_cancel_left]
  have H := (le_div_iff₀ (by positivity : 0 < 2*R)).mp (hy.trans (min_le_right _ _))
  let a := reference (leftGaps s c t) i.1 i.2
  have hu' : |y*a| ≤ |y| * R := (abs_mul _ _).le.trans (mul_le_mul_of_nonneg_left hb.2.1 (abs_nonneg _))
  have hv : y^2 ≤ |y| * R := by simpa [← sq] using mul_le_mul_of_nonneg_left hy' (abs_nonneg y)
  change |FKMLCritical.gain _ _ _ y| < ε
  unfold a at hu'
  rw [abs_lt]
  constructor <;> linarith only [H,abs_lt.mp hg,abs_le.mp hu',hv,sq_nonneg y,he]

end Single
end Asymptotics.FKMLTransition
