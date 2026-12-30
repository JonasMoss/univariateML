module

public import Asymptotics.Families.FKMLContactFastFaceStationary
public import Asymptotics.Families.FKMLContactGainShapes
public import Asymptotics.Families.FKMLContactShiftSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scores deciding the Gaussian shape face at a fast opposite endpoint

Profiling a free opposite shape subtracts its Fisher projection
when both physical coefficients can move. With one physical hold the
slope along the fixed interval instead determines the contrast.

## Deviations
The inward sign is negative when increasing the contact shape would
improve the profiled criterion. Zero is excluded from the sign test.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

def weightB (f : Free) (t : ℝ) :=
  if f.loc && f.scale && f.slow then -(Both.B t / Both.C t) else coeff f 1 t

def inward (f : Free) (t : ℝ) (Z : Pair) :=
  -directional (weightB f t) Z

def testScore (f : Free) (t : ℝ) (u : ℝ) := inward f t (FKMLJoint.score 1 t u)

theorem Adjustable.movable (hu : Adjustable f) : f.loc = true ∨ f.scale = true := by
  rcases hu with h|h
  · exact .inl h.1
  exact h.1

theorem Adjustable.active (hu : Adjustable f) : Vector.active f = true := by
  simpa [Vector.active] using hu.movable

theorem Adjustable.span (hu : Adjustable f) (hf : f.fast = true) (hs : f.slow = false) :
    f = spanMask := by
  obtain ⟨hl,hσ⟩ := hu.resolve_right (by simp [hs])
  rcases f with ⟨_,_,_,_⟩
  simp_all [spanMask]

theorem inward_signs (ht : t ∈ Ico (1/2:ℝ) 1) (hf : f.fast = true) (hu : Adjustable f)
    (Z : Pair) :
    (0 < inward f t Z → (gainShapes t f Z).1 < 0) ∧
    (inward f t Z < 0 →
      0 < directional (coeff f 1 t) (Z - Both.fisher t (gainShapes t f Z))) := by
  cases hs : f.slow
  · have hh := spanInfo_pos ht
    rw [hu.span hf hs]
    simp [inward,weightB,coeff,directional,gainShapes,spanMask,Both.fisher]
    refine ⟨fun h ↦ div_neg_of_neg_of_pos h hh,fun h ↦ ?_⟩
    rw [min_eq_left (div_pos h hh).le,mul_zero]
    exact h
  simp only [gainShapes,hf,hs,hu.active,shapeProjection,Bool.and_self,↓reduceIte]
  by_cases hc : f.loc = true ∧ f.scale = true
  · have hi := Both.schur_pos ht
    have hc' := Both.C_pos ht
    simp only [inward,weightB,coeff,hc.1,hc.2,hs,Bool.and_self,↓reduceIte,directional,
      Both.projectShape,neg_mul,div_mul_eq_mul_div,← sub_eq_add_neg]
    constructor
    · intro h
      exact (min_le_right _ _).trans_lt (div_neg_of_neg_of_pos (by linarith) hi)
    intro h
    have h₁ : 0 < Z.1 - Both.B t*Z.2/Both.C t := by linarith
    rw [min_eq_left (div_pos h₁ hi).le]
    simp [Both.fisher]
    field_simp at h₁ ⊢
    linarith
  have he : (f.loc && f.scale) = false := by simpa using hc
  have hh := heldInfo_pos f.loc ht
  simp only [inward,weightB,coeff,hs,he,Bool.false_and,Bool.false_eq_true,↓reduceIte,
    heldProjection,heldScore,FKMLJoint.project,one_mul,directional]
  constructor
  · intro h
    exact (min_le_right _ _).trans_lt (div_neg_of_neg_of_pos (by linarith) hh)
  intro h
  have hp : 0 < Z.1 + heldSlope f.loc 1 t * Z.2 := by linarith
  rw [min_eq_left (div_pos hp hh).le]
  simpa [Both.fisher] using hp

omit [IsProbabilityMeasure P] in
theorem score_eq (f : Free) (t : ℝ) (n : ℕ) (w : Ω) :
    normalizedScore s (testScore f t) n w =
      inward f t (normalizedScore s (FKMLJoint.score 1 t) n w) := by
  simp [normalizedScore,testScore,inward,directional,Prod.fst_sum,Prod.snd_sum,
    Finset.sum_add_distrib,← Finset.mul_sum]
  ring

theorem test_mean (f : Free) (ht : t ∈ Ico (1/2:ℝ) 1) :
    (∫ u, testScore f t u ∂unitLaw) = 0 := by
  have hi := (joint_memLp ht).integrable one_le_two
  unfold testScore inward directional
  rw [integral_neg,integral_add hi.fst (hi.snd.const_mul _),integral_const_mul,
    ← fst_integral hi,← snd_integral hi,joint_mean ht]
  simp

theorem test_mem (f : Free) (ht : t ∈ Ico (1/2:ℝ) 1) :
    MemLp (testScore f t) 2 unitLaw := by
  simpa only [testScore,inward,directional,one_mul] using!
    (joint_projection_memLp ht (1,weightB f t)).neg

theorem test_pos (f : Free) (ht : t ∈ Ico (1/2:ℝ) 1) :
    0 < ∫ u, (testScore f t u)^2 ∂unitLaw := by
  simpa only [testScore,inward,directional,one_mul,neg_sq] using!
    (joint_information_pos ht (w:=(1,weightB f t)) (by simp))

end FastFace
end Asymptotics.FKMLContact
