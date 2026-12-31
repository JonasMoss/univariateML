module

public import Asymptotics.Families.FKMLDoubleJoint
public import Asymptotics.Families.FKMLMixedOptimizer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Constrained local experiment at two critical FKML endpoints

## Deviations
Issue #142. The four flags are location, scale, left shape and right
shape in order. These are the optimizers of the limiting quadratic
experiment. Transfer to fitted parameters needs a likelihood comparison.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
namespace Asymptotics.FKMLDouble

abbrev Free := FKMLMixed.Free

/-- The endpoint velocities are in outward units of twice the true scale.
The witnesses are location velocity in scale units and relative scale velocity. -/
def directions (f : Free) : Submodule ℝ (V × V) where
  carrier := {p | ∃ a b : ℝ, (f.loc = false → a = 0) ∧ (f.scale = false → b = 0) ∧
    (f.fast = false → p.2 0 = 0) ∧ (f.slow = false → p.2 1 = 0) ∧
    p.1 0 = b - a/2 - 2*p.2 0 ∧ p.1 1 = b + a/2 - 2*p.2 1}
  zero_mem' := by exact ⟨0,0,by simp⟩
  add_mem' := by
    rintro p q ⟨a,b,ha,hb,hc,hd,hl,hr⟩ ⟨x,y,hx,hy,hz,hw,hu,hv⟩
    refine ⟨a+x,b+y,fun h ↦ by simp [ha h,hx h],fun h ↦ by simp [hb h,hy h],
      fun h ↦ by simp [hc h,hz h],fun h ↦ by simp [hd h,hw h],?_,?_⟩
    · simp [hl,hu]; ring
    · simp [hr,hv]; ring
  smul_mem' := by
    rintro k p ⟨a,b,ha,hb,hc,hd,hl,hr⟩
    refine ⟨k*a,k*b,fun h ↦ by simp [ha h],fun h ↦ by simp [hb h],
      fun h ↦ by simp [hc h],fun h ↦ by simp [hd h],?_,?_⟩
    · simp [hl]; ring
    · simp [hr]; ring

def ends (f : Free) := (directions f).map (LinearMap.fst ℝ V V)
def shapes (f : Free) := (directions f).comap (LinearMap.inr ℝ V V)

theorem ends_iff (f : Free) (e : V) :
    e ∈ ends f ↔ ∃ x : V, (e,x) ∈ directions f := by
  constructor
  · rintro ⟨⟨a,x⟩,hx,rfl⟩
    exact ⟨x,hx⟩
  rintro ⟨x,hx⟩
  exact ⟨(e,x),hx,rfl⟩

theorem shapes_iff (f : Free) (x : V) :
    x ∈ shapes f ↔ (f.loc = false → x 1 = x 0) ∧
      (f.scale = false → x 0 + x 1 = 0) ∧
      (f.fast = false → x 0 = 0) ∧ (f.slow = false → x 1 = 0) := by
  change (0,x) ∈ directions f ↔ _
  constructor
  · rintro ⟨a,b,ha,hb,hc,hd,hl,hr⟩
    simp only [PiLp.zero_apply] at hl hr
    exact ⟨fun h ↦ by linarith [ha h],fun h ↦ by linarith [hb h],hc,hd⟩
  rintro ⟨hl,hs,ha,hb⟩
  exact ⟨2*(x 1-x 0),x 0+x 1,fun h ↦ by simp [hl h],hs,ha,hb,by simp; ring,by simp; ring⟩

def J := Matrix.toEuclideanCLM (𝕜 := ℝ) (info (1/2) (1/2))

def identityInfo : Information (ContinuousLinearMap.id ℝ V) where
  symmetric := fun x y ↦ real_inner_comm _ _
  curvature := 1
  positive := one_pos
  lower := fun x ↦ by simp

def shapeInfo : Information J := matrixInformation shape_moments.posDef

def fit {A : V →L[ℝ] V} (H : Information A) (C : Submodule ℝ V) :=
  argmax C.isClosed_of_finiteDimensional C.zero_mem H

theorem fit_continuous {A : V →L[ℝ] V} (H : Information A) (C : Submodule ℝ V) :
    Continuous (fit H C) :=
  (argmax_lipschitz C.isClosed_of_finiteDimensional C.convex C.zero_mem H).continuous

theorem fit_spec {A : V →L[ℝ] V} (H : Information A) (C : Submodule ℝ V) (z : V) :
    fit H C z ∈ C ∧ IsMinOn (criterion A z) C (fit H C z) :=
  argmax_spec C.isClosed_of_finiteDimensional C.zero_mem H z

theorem fit_growth {A : V →L[ℝ] V} (H : Information A) (C : Submodule ℝ V)
    (z x : V) (hx : x ∈ C) :
    H.curvature / 2 * ‖x - fit H C z‖^2 ≤ criterion A z x - criterion A z (fit H C z) :=
  growth C.convex H (fit_spec H C z).1 hx (fit_spec H C z).2

abbrev Input := ℝ × ℝ × V

def endpointScore (z : Input) := vec (z.1,z.2.1)
def bestEnds (f : Free) (z : Input) := fit identityInfo (ends f) (endpointScore z)
def bestShape (f : Free) (z : Input) := fit shapeInfo (shapes f) z.2.2

def report (f : Free) (z : Input) :=
  let e := bestEnds f z
  let x := bestShape f z
  ((e,x), -criterion (ContinuousLinearMap.id ℝ V) (endpointScore z) e - criterion J z.2.2 x)

theorem continuous_endpointScore : Continuous endpointScore := by
  unfold endpointScore vec
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp <;> fun_prop

theorem continuous_ends (f : Free) : Continuous (bestEnds f) :=
  (fit_continuous identityInfo (ends f)).comp continuous_endpointScore

theorem continuous_shape (f : Free) : Continuous (bestShape f) :=
  (fit_continuous shapeInfo (shapes f)).comp continuous_snd.snd

theorem report_continuous (f : Free) : Continuous (report f) := by
  have he := continuous_endpointScore
  have h := continuous_ends f
  have k := continuous_shape f
  unfold report criterion
  dsimp only
  fun_prop

theorem projected_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (f : Free) :
    TendstoInDistribution (fun n w ↦ report f (scores s n w)) atTop (report f) (fun _ ↦ P) law :=
  (joint_score s).continuous_comp (report_continuous f)

end Asymptotics.FKMLDouble
