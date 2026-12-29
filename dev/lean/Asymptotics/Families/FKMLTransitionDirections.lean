module

public import Asymptotics.Families.FKMLTransitionOracle
public import Asymptotics.Families.FKMLDoubleOracle
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical–fractional endpoint geometry with holds

## Deviations
Issue #142. The left shape is critical (slow), the right shape fractional
(fast). The scale velocity is relative and the location velocity is in
units of true scale. The separated fit is for the eleven patterns with
at least two parameters free.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLGlobal
open Asymptotics.Face
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
abbrev Free := FKMLMixed.Free

def directions (t : ℝ) (f : Free) : Submodule ℝ ((ℝ × ℝ) × V) where
  carrier := {p | ∃ a b : ℝ, (f.loc = false → a = 0) ∧ (f.scale = false → b = 0) ∧
    (f.slow = false → p.2 0 = 0) ∧ (f.fast = false → p.2 1 = 0) ∧
    p.1.1 = b - c*a - p.2 0/c ∧ p.1.2 = b + t*a - p.2 1/t}
  zero_mem' := ⟨0,0,by simp⟩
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

def shapes (t : ℝ) (f : Free) :=
  (directions t f).comap (LinearMap.inr ℝ (ℝ × ℝ) V)

def holds (t : ℝ) (f : Free) : Set Chart :=
  {q | q ∈ domain ∧ (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = c) ∧
    (f.slow = false → q.2.1 = c) ∧ (f.fast = false → q.2.2 = t)}

/-- Adjust the two shape errors so that the endpoint equations are exact. -/
def encode (t : ℝ) (q : Chart) :=
  ((toChart c t q).1,vec (q.1.2*(q.2.1-c)/q.2.1,2*t*q.1.2*(q.2.2-t)/q.2.2))

variable {t : ℝ} {f : Free}

theorem encode_mem (ht : 0 < t) {q : Chart} (hq : q ∈ holds t f)
    (hl : 0 < q.2.1) (hr : 0 < q.2.2) : encode t q ∈ directions t f := by
  obtain ⟨_,ha,hb,hx,hy⟩ := hq
  refine ⟨2*(q.1.1-1),2*q.1.2-1,fun h ↦ by simp [ha h],fun h ↦ by rw [hb h]; norm_num,
    fun h ↦ by simp [encode,vec,hx h],fun h ↦ by simp [encode,vec,hy h],?_,?_⟩
  all_goals simp [encode,vec,toChart]; field_simp; ring

theorem full_ends (ht : 0 < t) (hf : FKMLDouble.twoFree f) (e : ℝ × ℝ) :
    ∃ v, (e,v) ∈ directions t f := by
  rcases hf with ⟨a,b⟩|⟨a,b⟩|⟨a,b⟩|⟨a,b⟩|⟨a,b⟩|⟨a,b⟩
  · refine ⟨0,(e.2-e.1)/(t+c),(t*e.1+c*e.2)/(t+c),?_⟩
    simp [a,b]; constructor <;> field_simp <;> ring
  · refine ⟨vec (0,t*(-2*t*e.1-e.2)),-2*e.1,0,?_⟩
    simp [a,b,vec]; field_simp; ring
  · refine ⟨vec (-c*(e.1+c*e.2/t),0),e.2/t,0,?_⟩
    simp [a,b,vec]; constructor <;> field_simp; ring
  · refine ⟨vec (0,t*(e.1-e.2)),0,e.1,?_⟩
    simp [a,b,vec]; field_simp; ring
  · refine ⟨vec (c*(e.2-e.1),0),0,e.2,?_⟩
    simp [a,b,vec]; ring
  · refine ⟨vec (-c*e.1,-t*e.2),0,0,?_⟩
    simp [a,b,vec]; constructor <;> field_simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1/2:ℝ) 1)

/-- The endpoint pair can be lifted to the held model and the residual
shape fit optimizes the separated criterion. -/
theorem held_oracle (hf : FKMLDouble.twoFree f) :
    (∀ e, ∃ v, (e,v) ∈ directions t f) ∧
    (∀ᶠ i in highProbability P,
      let a := project ht (shapes t f) (both s ht i.1 i.2)
      a.1 ∈ feasible s (shapes t f) t i.1 i.2 ∧
      IsMaxOn (value s t i.1 i.2) (feasible s (shapes t f) t i.1 i.2) a.1 ∧
      value s t i.1 i.2 a.1 = a.2) ∧
    TendstoInDistribution (fun n w ↦ project ht (shapes t f) (both s ht n w)) atTop
      (project ht (shapes t f) ∘ bothReport t) (fun _ ↦ P) (experiment t) :=
  ⟨full_ends (by linarith [ht.1]) hf,project_max s ht _,project_limit s ht _⟩

end Asymptotics.FKMLTransition
