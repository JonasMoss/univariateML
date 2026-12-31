module

public import Asymptotics.Families.FKMLTransitionRatio
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Families.FKMLGlobalBase
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact reflection of the held FKML likelihood, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)
    {Q : ℕ → Ω → Chart}

/-- Reflection about the standardized location one. -/
def reflectChart (q : Chart) : Chart := ((2-q.1.1,q.1.2),q.2.2,q.2.1)

theorem mirror_twice (q : Chart) : reflectChart (reflectChart q) = q := by simp [reflectChart]

theorem mirror_domain {q : Chart} (hq : q ∈ domain) : reflectChart q ∈ domain :=
  ⟨hq.1,hq.2.2,hq.2.1⟩

theorem mirror_physical (q : Chart) (u : ℝ) :
    physical (reflectChart q) (1-u) = 2-physical q u := by
  simp only [physical,reflectChart,sub_sub_cancel]
  ring

theorem mirror_density {q : Chart} (hq : q ∈ domain) (x : ℝ) :
    density (2-x) (reflectChart q) = density x q := by
  have rev {u : ℝ} (hu : u ∈ Ioo (0:ℝ) 1) : 1-u ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  by_cases h : ∃ u ∈ Ioo (0:ℝ) 1, physical q u = x
  · obtain ⟨u,hu,rfl⟩ := h
    rw [← mirror_physical,density_on (mirror_domain hq) (rev hu),density_on hq hu]
    simp [weight,reflectChart,add_comm]
  have h' : ¬ ∃ u ∈ Ioo (0:ℝ) 1, physical (reflectChart q) u = 2-x := by
    rintro ⟨u,hu,he⟩
    apply h
    refine ⟨1-u,rev hu,?_⟩
    simpa [mirror_twice,he] using mirror_physical (reflectChart q) u
  have hc : contact (reflectChart q) (2-x) ↔ contact q x := by
    simp only [contact,reflectChart]
    constructor
    · rintro (⟨ha,hb⟩|⟨ha,hb⟩)
      · exact Or.inr ⟨ha,by linarith⟩
      exact Or.inl ⟨ha,by linarith⟩
    rintro (⟨ha,hb⟩|⟨ha,hb⟩)
    · exact Or.inr ⟨ha,by linarith⟩
    exact Or.inl ⟨ha,by linarith⟩
  rw [density,dite_eq_right h',density,dite_eq_right h,hc]
  rfl

/-- The mask is indexed by rate. Here slow is the right shape and fast the left. -/
def rightHolds (t : ℝ) (f : Free) : Set Chart :=
  {q | q ∈ domain ∧ (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = c) ∧
    (f.slow = false → q.2.2 = c) ∧ (f.fast = false → q.2.1 = t)}

theorem mirror_holds {q : Chart} : reflectChart q ∈ holds t f ↔ q ∈ rightHolds t f := by
  have he : 2-q.1.1 = 1 ↔ q.1.1 = 1 := by constructor <;> intro h <;> linarith
  simp only [holds,rightHolds,mem_ofPred_eq,domain,reflectChart,he]
  tauto

def rightTruth (t : ℝ) : Chart := ((1,c),t,c)

def rightTotal (t : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  ∑ j ∈ Finset.range n, logE (physical (rightTruth t) (inside (s.obs j w))) q

def RightFit (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ n ≥ 3, Q n w ∈ rightHolds t f ∧ IsMaxOn (rightTotal s t n w) (rightHolds t f) (Q n w)

omit [IsProbabilityMeasure P] in
theorem mirror_total {q : Chart} (hq : q ∈ domain) (t : ℝ) (n : ℕ) (w : Ω) :
    logTotal (orientedRight s) t n w (reflectChart q) = rightTotal s t n w q := by
  unfold logTotal extendedTotal rightTotal
  apply Finset.sum_congr rfl
  intro j _
  let u := inside (s.obs j w)
  have hu : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr (inside_mem _).2,sub_lt_self _ (inside_mem _).1⟩
  change logE (gap c t (inside (1-u))) (reflectChart q) = logE (physical (rightTruth t) u) q
  rw [show inside (1-u) = 1-u from ite_eq_left hu,← true_gap (by norm_num : 0 < c),
    show trueParam c t = reflectChart (rightTruth t) by norm_num [reflectChart,rightTruth,trueParam],
    mirror_physical]
  simp only [logE,AffinityWindow.logL,mirror_density hq]

def reflected (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) := reflectChart (Q n w)

omit [IsProbabilityMeasure P] in
theorem right_iff : RightFit s t f Q ↔ GlobalFit (orientedRight s) t f (reflected Q) := by
  constructor
  · intro h
    filter_upwards [h] with w hw n hn
    obtain ⟨hp,hm⟩ := hw n hn
    refine ⟨mirror_holds.mpr hp,?_⟩
    intro q hq
    have hy : reflectChart q ∈ rightHolds t f :=
      mirror_holds.mp (by rw [mirror_twice]; exact hq)
    change logTotal _ t n w q ≤ logTotal _ t n w (reflectChart (Q n w))
    have he := mirror_total s hy.1 t n w
    rw [mirror_twice] at he
    rw [he,mirror_total s hp.1]
    exact hm hy
  intro h
  filter_upwards [h] with w hw n hn
  obtain ⟨hp,hm⟩ := hw n hn
  have hx := mirror_holds.mp hp
  refine ⟨hx,?_⟩
  intro q hq
  change rightTotal s t n w q ≤ rightTotal s t n w (Q n w)
  rw [← mirror_total s hq.1,← mirror_total s hx.1]
  exact hm (mirror_holds.mpr hq)

end Asymptotics.FKMLTransition
