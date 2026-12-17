module

public import Asymptotics.Families.NIGLevyEvents
public import Asymptotics.Basic.SigmaCompactSelection
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable choices for finite NIG and inverse Gaussian escape

The unconstrained trial domains are open in data and coefficients.
For each mask, dominance over fixed competitors gives a relatively
closed graph. Intersecting with the closed location constraint and
the set of allowed orientations preserves sigma compactness.

## Deviations

The IG comparison is over supported positive-rate IG witnesses. Within
each branch choices need only maximize on its attainment event.
-/

@[expose] public section
open Set Real Topology Filter MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGLevySelect
open NIGDistinctEscape NIGLevyFit NIGIGOrientation SigmaCompactSelection

variable {n : ℕ} {ε : ℝ}

section Transport
variable (he : ε = 1 ∨ ε = -1) (held : Bool) (μ : ℝ) (y : Fin n → ℝ)
include he

private theorem bound_iff (b : ℝ) :
    (∀ p ∈ trials held 0, finLogLikelihood nigLog (fun i ↦ ε * (y i - μ)) p ≤ b) ↔
      ∀ p ∈ trials held μ, finLogLikelihood nigLog y p ≤ b := by
  have e (p : Param) : finLogLikelihood nigLog (fun i ↦ ε * (y i - μ)) (orient ε μ p) =
      finLogLikelihood nigLog y p := by simp only [finLogLikelihood, log_eq he]
  constructor
  · intro h p hp
    rw [← e]
    exact h _ ((orient_mem he held p).mpr hp)
  · intro h p hp
    rw [← orient_restore he μ p, e]
    apply h
    rwa [← orient_mem he, orient_restore he]

theorem rawFinite_iff (p : Param) :
    RawFinite held 0 (fun i ↦ ε * (y i - μ)) (orient ε μ p) ↔ RawFinite held μ y p := by
  rw [RawFinite, RawFinite, orient_mem he, bound_iff he]
  simp only [finLogLikelihood, log_eq he]

theorem finite_iff :
    Finite held 0 (fun i ↦ ε * (y i - μ)) ↔ Finite held μ y := by
  constructor
  · rintro ⟨p, hp⟩
    refine ⟨restore ε μ p, (rawFinite_iff he held μ y _).mp ?_⟩
    rwa [orient_restore he]
  · rintro ⟨p, hp⟩
    exact ⟨orient ε μ p, (rawFinite_iff he held μ y _).mpr hp⟩

theorem rawIG_iff (σ H T u : ℝ) :
    RawIG held 0 (fun i ↦ ε * (y i - μ)) (ε * σ) H T (ε * (u - μ)) ↔
      RawIG held μ y σ H T u := by
  have e (x : ℝ) : ε * σ * (ε * (x - μ) - ε * (u - μ)) = σ * (x - u) := by
    rcases he with rfl | rfl <;> ring
  have hε : ε ≠ 0 := by rcases he with rfl | rfl <;> norm_num
  simp only [RawIG, bound_iff he, e, mul_eq_zero, hε, false_or, sub_eq_zero]

theorem ig_iff : IGWin held 0 (fun i ↦ ε * (y i - μ)) ↔ IGWin held μ y := by
  constructor
  · rintro ⟨σ, H, T, u, hs, hw⟩
    refine ⟨ε * σ, H, T, μ + ε * u, ?_, (rawIG_iff he held μ y _ _ _ _).mp ?_⟩
    · rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num
    · rcases he with rfl | rfl <;> simpa using hw
  · rintro ⟨σ, H, T, u, hs, hw⟩
    refine ⟨_, _, _, _, ?_, (rawIG_iff he held μ y σ H T u).mpr hw⟩
    rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num

end Transport

private theorem intersect {X : Type*} [TopologicalSpace X] {A B : Set X}
    (ha : IsSigmaCompact A) (hb : IsClosed B) : IsSigmaCompact (A ∩ B) := by
  obtain ⟨K,hK,rfl⟩ := ha
  exact ⟨fun i ↦ K i ∩ B, fun i ↦ (hK i).inter_right hb, (iUnion_inter _ _).symm⟩

private abbrev Space (n : ℕ) := (Fin n → ℝ) × Param

variable (held : Bool) (μ : ℝ)

private theorem held_closed (n : ℕ) :
    IsClosed {z : Space n | held = true → z.2.2.2.2 = μ} := by
  cases held
  · simp
  · simp only [forall_true_left]
    exact isClosed_eq (by fun_prop) continuous_const

private theorem trial_continuous (q : trials held μ) :
    Continuous (fun y : Fin n → ℝ ↦ finLogLikelihood nigLog y q.val) := by
  unfold finLogLikelihood nigLog
  exact continuous_finsetSum _ fun i _ ↦
    ((observationDensity_continuous q.property.1).comp (continuous_apply i)).log
      (fun _ ↦ (observationDensity_pos q.property.1 _).ne')

private theorem finite_sigma (n : ℕ) :
    IsSigmaCompact {z : Space n | RawFinite held μ z.1 z.2} := by
  let D : Set (Space n) := {z | z.2 ∈ feasible}
  have ho : IsOpen D := by
    simp only [D, feasible, ofPred_and]
    exact (isOpen_lt continuous_const (by fun_prop)).inter (isOpen_lt (by fun_prop) (by fun_prop))
  have hc : ContinuousOn (fun z ↦ finLogLikelihood nigLog z.1 z.2) D := by
    unfold finLogLikelihood nigLog
    refine continuousOn_finsetSum _ fun i _ ↦ ContinuousOn.log ?_
      (fun z hz ↦ (observationDensity_pos hz _).ne')
    intro z hz
    exact bounded_shape_face ((abs_nonneg _).trans hz.2.le) hz.1
      (continuous_snd.fst.continuousWithinAt) (continuous_snd.snd.fst.continuousWithinAt)
      (continuous_snd.snd.snd.fst.continuousWithinAt)
      (((continuous_apply i).comp continuous_fst).sub
        continuous_snd.snd.snd.snd).continuousWithinAt
      (eventually_mem_nhdsWithin.mono fun z hz ↦ (abs_nonneg _).trans hz.2.le)
  have h := dominance ho hc (fun q : trials held μ ↦ fun z ↦ finLogLikelihood nigLog z.1 q.val)
    (fun q ↦ ((trial_continuous held μ q).comp continuous_fst).continuousOn)
  convert intersect h (held_closed held μ n) using 1
  ext z
  simp only [mem_inter_iff, D, RawFinite, mem_ofPred_eq, Subtype.forall]
  exact ⟨fun h ↦ ⟨⟨h.1.1, h.2⟩, h.1.2⟩, fun h ↦ ⟨⟨h.1.1, h.2⟩, h.1.2⟩⟩

theorem measurable_finite (n : ℕ) :
    MeasurableSet {y : Fin n → ℝ | Finite held μ y} :=
  measurable_projection (finite_sigma held μ n)

private def igGraph (n : ℕ) : Set (Space n) :=
  {z | (z.2.1 = 1 ∨ z.2.1 = -1) ∧ RawIG held μ z.1 z.2.1 z.2.2.1 z.2.2.2.1 z.2.2.2.2}

private theorem ig_sigma (n : ℕ) : IsSigmaCompact (igGraph held μ n) := by
  let x (i : Fin n) (z : Space n) := z.2.1 * (z.1 i - z.2.2.2.2)
  have hxc (i : Fin n) : Continuous (x i) := by unfold x; fun_prop
  let D : Set (Space n) := {z | 0 < z.2.2.1 ∧ 0 < z.2.2.2.1 ∧ ∀ i, 0 < x i z}
  have ho : IsOpen D := by
    simp only [D, ofPred_and, ofPred_forall]
    refine (isOpen_lt continuous_const (by fun_prop)).inter
      ((isOpen_lt continuous_const (by fun_prop)).inter ?_)
    exact isOpen_iInter_of_finite fun i ↦ isOpen_lt continuous_const (hxc i)
  have hc : ContinuousOn (fun z ↦
      ∑ i, log (igDensity z.2.2.1 z.2.2.2.1 (x i z))) D := by
    refine continuousOn_finsetSum _ fun i _ ↦ ?_
    intro z hz
    have hH := hz.1
    have hx := hz.2.2 i
    have ht : ContinuousAt (fun w : Space n ↦ log (√(w.2.2.1/(2*π*(x i w)^3)) *
        exp (√(2*w.2.2.1*w.2.2.2.1)-w.2.2.1/(2*x i w)-w.2.2.2.1*x i w))) z := by
      fun_prop (disch := positivity)
    exact ht.continuousWithinAt.congr (fun w hw ↦ by
      simp only [igDensity, ite_eq_left (hw.2.2 i)]) (by simp only [igDensity, ite_eq_left hx])
  have h := dominance ho hc (fun q : trials held μ ↦ fun z ↦ finLogLikelihood nigLog z.1 q.val)
    (fun q ↦ ((trial_continuous held μ q).comp continuous_fst).continuousOn)
  have hs : IsClosed {z : Space n | z.2.1 = 1 ∨ z.2.1 = -1} :=
    (isClosed_eq continuous_snd.fst continuous_const).union
      (isClosed_eq continuous_snd.fst continuous_const)
  convert intersect h (hs.inter (held_closed held μ n)) using 1
  ext z
  simp only [igGraph, RawIG, mem_inter_iff, D, mem_ofPred_eq, Subtype.forall, x]
  tauto

private theorem ig_graph_iff (y : Fin n → ℝ) :
    IGWin held μ y ↔ ∃ p, (y, p) ∈ igGraph held μ n := by
  simp only [IGWin, igGraph, mem_ofPred_eq, Prod.exists]

theorem measurable_ig (n : ℕ) :
    MeasurableSet {y : Fin n → ℝ | IGWin held μ y} := by
  simp_rw [ig_graph_iff]
  exact measurable_projection (ig_sigma held μ n)

theorem exists_rule : Nonempty (Rule held μ) := by
  choose f hf hw using fun n ↦ selector (finite_sigma held μ n)
  choose g hg hv using fun n ↦ selector (ig_sigma held μ n)
  exact ⟨⟨f,g,hf,hg,hw,fun n y hy ↦ hv n y ((ig_graph_iff held μ y).mp hy)⟩⟩

end Asymptotics.NIGLevySelect
