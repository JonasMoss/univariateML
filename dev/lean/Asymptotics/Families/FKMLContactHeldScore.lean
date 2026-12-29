module

public import Asymptotics.Families.FKMLContactHeldFit
public import Asymptotics.Families.FKMLContactGapBothCurvature
public import Asymptotics.Families.FKMLContactLeftJointUniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Projecting the shape score along the held-coordinate path, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def heldScore (L : Bool) (t : ℝ) (z : Pair) := FKMLJoint.project (1,heldSlope L 1 t) z

def heldInfo (L : Bool) (t : ℝ) := ∫ p, (heldScore L t (score 1 t p))^2 ∂unitLaw

def heldProjection (L : Bool) (t : ℝ) (z : Pair) : Pair :=
  let x := min 0 (heldScore L t z/heldInfo L t)
  (x,heldSlope L 1 t*x)

theorem heldProjection_cont (L : Bool) (t : ℝ) : Continuous (heldProjection L t) := by
  unfold heldProjection heldScore FKMLJoint.project
  fun_prop

variable {t ε : ℝ}
theorem heldInfo_pos (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) : 0 < heldInfo L t :=
  joint_information_pos ht (w:=(1,heldSlope L 1 t)) (by simp)

theorem held_score_error (L : Bool) (_ht : t ∈ Ico (1/2:ℝ) 1) {R : ℝ} (_hR : 0 < R)
    (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ {b : ℝ} {x z g : Pair}, ‖z‖ ≤ R → |b-t| ≤ δ → ‖x‖ ≤ δ →
      ‖g - (z - Both.fisher t x)‖ ≤ δ*(1+‖x‖) → |heldScore L b g-heldScore L t z| ≤ ε := by
  have hc : Continuous (fun y : ℝ × Pair × Pair ↦
      |heldScore L y.1 (y.2.2 - Both.fisher t y.2.1)| + |heldSlope L 1 y.1-heldSlope L 1 t| * R) := by
    cases L <;> unfold heldScore heldSlope FKMLJoint.project Both.fisher <;> simp <;> fun_prop
  obtain ⟨d,hd,h⟩ := Metric.mem_nhds_iff.mp (hc.continuousAt (x:=(t,0,0))
    (gt_mem_nhds (show |heldScore L t ((0:Pair) - Both.fisher t 0)| +
      |heldSlope L 1 t-heldSlope L 1 t| * R < ε by simpa [heldScore,FKMLJoint.project,Both.fisher])))
  let δ := min 1 (d/4)
  refine ⟨δ,by unfold δ; positivity,?_⟩
  intro b x z g hz hb hx hg
  let u := g-(z-Both.fisher t x)
  have hu : ‖u‖ < d := by
    have hd' : δ ≤ d/4 := min_le_right _ _
    exact hg.trans_lt ((mul_le_mul_of_nonneg_left
      (show 1+‖x‖ ≤ 2 by linarith [show δ ≤ 1 from min_le_left _ _])
      (show 0 ≤ δ by unfold δ; positivity)).trans_lt (by linarith))
  have hs : δ < d := lt_of_le_of_lt (min_le_right _ _) (by linarith)
  have h₁ : (b,x,u) ∈ Metric.ball (t,(0:Pair),(0:Pair)) d := by
    simp only [Metric.mem_ball,Prod.dist_eq,max_lt_iff,Real.dist_eq,dist_zero_right]
    exact ⟨hb.trans_lt hs,hx.trans_lt hs,hu⟩
  have hh : |heldScore L b (u-Both.fisher t x)|+|heldSlope L 1 b-heldSlope L 1 t| * R < ε := h h₁
  rw [show heldScore L b g-heldScore L t z =
    heldScore L b (u-Both.fisher t x)+(heldSlope L 1 b-heldSlope L 1 t)*z.2 by
      simp [u,heldScore,FKMLJoint.project]; ring]
  apply (abs_add_le _ _).trans
  rw [abs_mul]
  exact (add_le_add le_rfl (mul_le_mul_of_nonneg_left ((norm_snd_le z).trans hz)
    (abs_nonneg _))).trans hh.le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

theorem raw_score_tight {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E]
    [BorelSpace E] [SecondCountableTopology E] (ht : t ∈ Ico (1/2:ℝ) 1)
    {F : Pair → E} (hc : Continuous F) :
    BoundedInProbability P (fun n w ↦ F (normalizedScore s (score 1 t) n w)) := by
  simp_rw [both_raw_eq]
  have h := boundedInProbability_of_limit ((both_clt s ht).continuous_comp
    (show Continuous (fun z : V ↦ F (z 0,z 1)) by fun_prop))
  exact h

omit [IsProbabilityMeasure P] in
theorem held_score_eq (L : Bool) (t : ℝ) (n : ℕ) (w : Ω) (Y : ℝ) :
    bothGradient s L t n w Y 1 / √(n:ℝ) =
      let b := heldShape L t (fixedEdge s t n w) Y 1
      heldScore L b ((√(n:ℝ))⁻¹ • jointSum s t n w Y 1 b) := by
  simp only [bothGradient,heldShape,heldScore,FKMLJoint.project,jointSum,Prod.smul_fst,Prod.smul_snd,
    Prod.fst_sum,Prod.snd_sum,Finset.sum_add_distrib,smul_eq_mul,← Finset.mul_sum]
  ring

end Asymptotics.FKMLContact
