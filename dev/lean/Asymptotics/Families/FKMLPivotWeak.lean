module

public import Asymptotics.Families.FKMLShiftBridge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fast shape tangents for mixed FKML limits

## Deviations
Issue #114. The slow shape is held fixed. With the fractional endpoint
fixed, the fast shape varies together with either location or scale.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

/-- Tangent in the coordinates log scale, fast shape, slow shape.
A true flag means scale varies. A false flag means location varies. -/
def pivotVector (k : Bool) (t : ℝ) : V :=
  WithLp.toLp 2 ![if k then 1 / t else 0, 1, 0]

def pivotScore (k : Bool) (t r p : ℝ) := ⟪score t r p, pivotVector k t⟫

def pivotInfo (k : Bool) (t r : ℝ) :=
  ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3) (info t r) (pivotVector k t), pivotVector k t⟫

theorem pivotScore_false (t r p : ℝ) :
    pivotScore false t r p = leftScore t r p - locationScore t r p / t ^ 2 := by
  simp [pivotScore, score, pivotVector, PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply]

theorem pivotScore_true {t : ℝ} (ht : 0 < t) (r p : ℝ) :
    pivotScore true t r p = leftScore t r p + scaleScore t r p / t := by
  simp [pivotScore, score, pivotVector, PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply]
  field_simp
  ring

variable {t r : ℝ}

theorem pivotScore_measurable (k : Bool) (t r : ℝ) : Measurable (pivotScore k t r) :=
  (show Continuous (fun v : V ↦ ⟪v, pivotVector k t⟫) from
    continuous_id.inner continuous_const).measurable.comp (measurable_score t r)

theorem pivotScore_memLp (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    MemLp (pivotScore k t r) 2 unitLaw :=
  (moments ht hr).square_integrable _

theorem pivotScore_mean (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    (∫ p, pivotScore k t r p ∂unitLaw) = 0 :=
  (moments ht hr).centered _

theorem pivotScore_variance (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Var[pivotScore k t r; unitLaw] = pivotInfo k t r :=
  (moments ht hr).variance _

theorem pivotInfo_eq (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    pivotInfo k t r = ∫ p, (pivotScore k t r p) ^ 2 ∂unitLaw := by
  rw [← pivotScore_variance k ht hr,
    variance_eq_integral (pivotScore_measurable k t r).aemeasurable,
    pivotScore_mean k ht hr]
  simp

theorem pivotInfo_pos (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) : 0 < pivotInfo k t r := by
  rw [pivotInfo, real_inner_comm, Matrix.inner_toEuclideanCLM]
  have hv : WithLp.ofLp (pivotVector k t) ≠ 0 := by
    intro h
    simpa [pivotVector] using congrFun h 1
  simpa using (Matrix.posDef_iff_dotProduct_mulVec.mp (moments ht hr).posDef).2 hv

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def pivotCentral (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (k : Bool)
    (n : ℕ) (w : Ω) := ⟪central s d q n w, pivotVector k (orient d q).2.1⟫

def pivotTarget (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (k : Bool)
    (n : ℕ) (w : Ω) :=
  pivotCentral s d q k n w / pivotInfo k (orient d q).2.1 (orient d q).2.2

def pivotError (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  √(n : ℝ) * ((orient d (Q n w)).2.1 - (orient d q).2.1)

def pivotClose (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (k : Bool)
    (Q B : ℕ → Ω → Chart) : Prop :=
  ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
    |scaledShift d q B n w| ≤ R → |pivotTarget s d q k n w| ≤ R → |minLS s d q n w| ≤ R →
      |minLS s d q n w| ≤ R * (minLS s d q n w + scaledShift d q B n w) →
      |scaledShift d q Q n w - scaledShift d q B n w| < ε ∧
      |pivotError d q Q n w - pivotTarget s d q k n w| < ε

end Asymptotics.FKMLMixed
