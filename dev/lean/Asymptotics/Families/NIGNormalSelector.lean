module

public import Asymptotics.Families.NIGNormalWin
public import Asymptotics.Basic.SigmaCompactSelection
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable winners on the normal and inverse Gaussian boundary

On each open support domain the continuous objective must dominate
every fixed ordinary competitor. Closed mask constraints and the
approachability constraint preserve sigma compactness of the joint
graphs. This gives measurable attainment events and an exact selection.

## Deviations

The rule takes an ordinary winner when both branches attain. Its output
is unrestricted if neither branch attains.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGNormalFit
open NIGDistinctEscape hiding V
open NIGNormalDecision NIGBoundaryNormalInformation NIGBoundaryNormalSeam
open NIGNormalConeChart SigmaCompactSelection

structure Rule (m : Mask) where
  fit : ∀ n : ℕ, (Fin n → ℝ) → V
  meas : ∀ n, Measurable (fit n)
  spec : ∀ n y, (∃ u, Win m y u) → Win m y (fit n y)

private theorem intersect {X : Type*} [TopologicalSpace X] {A B : Set X}
    (ha : IsSigmaCompact A) (hb : IsClosed B) : IsSigmaCompact (A ∩ B) := by
  obtain ⟨K,hK,rfl⟩ := ha
  exact ⟨fun i ↦ K i ∩ B, fun i ↦ (hK i).inter_right hb, (iUnion_inter _ _).symm⟩

private abbrev Space (n : ℕ) := (Fin n → ℝ) × Param
private abbrev ChartSpace (n : ℕ) := (Fin n → ℝ) × V

variable (m : Mask) {n : ℕ}

private theorem trial_continuous (q : trials m) :
    Continuous (fun y : Fin n → ℝ ↦ finLogLikelihood nigLog y q.val) := by
  unfold finLogLikelihood nigLog
  exact continuous_finsetSum _ fun i _ ↦
    ((observationDensity_continuous q.property.1).comp (continuous_apply i)).log
      (fun _ ↦ (observationDensity_pos q.property.1 _).ne')

private def finiteGraph (n : ℕ) : Set (Space n) :=
  {z | z.2 ∈ trials m ∧ ∀ q ∈ trials m,
    finLogLikelihood nigLog z.1 q ≤ finLogLikelihood nigLog z.1 z.2}

private theorem finite_sigma (n : ℕ) : IsSigmaCompact (finiteGraph m n) := by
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
  have h := dominance ho hc (fun q : trials m ↦ fun z ↦ finLogLikelihood nigLog z.1 q.val)
    (fun q ↦ ((trial_continuous m q).comp continuous_fst).continuousOn)
  have hh : IsClosed {z : Space n | match m with
      | .free => True
      | .location k => z.2.2.2.2 = -k
      | .both k => z.2.2.2.2 = -k ∧ z.2.2.1 = k} := by
    cases m
    · simp
    · exact isClosed_eq (by fun_prop) continuous_const
    · exact (isClosed_eq (by fun_prop) continuous_const).inter
        (isClosed_eq (by fun_prop) continuous_const)
  convert intersect h hh using 1
  ext z
  simp only [finiteGraph, mem_inter_iff, D, mem_ofPred_eq, Subtype.forall]
  cases m <;> exact ⟨fun h ↦ ⟨⟨h.1.1, h.2⟩, h.1.2⟩, fun h ↦ ⟨⟨h.1.1, h.2⟩, h.1.2⟩⟩

theorem measurable_finite (n : ℕ) : MeasurableSet {y : Fin n → ℝ |
    ∃ p ∈ trials m, ∀ q ∈ trials m, finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y p} :=
  measurable_projection (finite_sigma m n)

private def faceGraph (n : ℕ) : Set (ChartSpace n) :=
  {z | z.2 ∈ closure (coords '' trials m) ∧ z.2 3 = 0 ∧ 0 < 1 + z.2 1 ∧
    (∀ i, 0 < 1 + z.2 2 * ((z.1 i - z.2 0) / sqrt (1 + z.2 1))) ∧
    ∀ q ∈ trials m, finLogLikelihood nigLog z.1 q ≤ ∑ i, proxy z.2 (z.1 i)}

private theorem face_sigma (n : ℕ) : IsSigmaCompact (faceGraph m n) := by
  let x (i : Fin n) (z : ChartSpace n) := (z.1 i - z.2 0) / sqrt (1 + z.2 1)
  let S : Set (ChartSpace n) := {z | 0 < 1 + z.2 1 ∧ ∀ i, 0 < 1 + z.2 2 * x i z}
  have hxc (i : Fin n) (z : ChartSpace n) (hz : 0 < 1 + z.2 1) :
      ContinuousAt (x i) z := by
    unfold x
    fun_prop (disch := positivity)
  have ho : IsOpen S := by
    rw [isOpen_iff_mem_nhds]
    intro z hz
    have hv : ContinuousAt (fun w : ChartSpace n ↦ 1 + w.2 1) z := by fun_prop
    have hx (i : Fin n) : ContinuousAt (fun w : ChartSpace n ↦ 1 + w.2 2 * x i w) z := by
      have := hxc i z hz.1
      fun_prop
    exact (hv.eventually (lt_mem_nhds hz.1)).and
      (eventually_all.mpr fun i ↦ (hx i).eventually (lt_mem_nhds (hz.2 i)))
  let L (z : ChartSpace n) := ∑ i, (smoothSecond (z.2 2) 0 (x i z) - log (1 + z.2 1) / 2)
  have hc : ContinuousOn L S := by
    refine continuousOn_finsetSum _ fun i _ ↦ ?_
    intro z hz
    have hx := hxc i z hz.1
    have hv := hz.1
    have ht := hz.2 i
    have hd : 0 < D (z.2 2) 0 (x i z) := by
      simp only [D, zero_mul, add_zero]
      exact sq_pos_of_pos ht
    have hp : 0 < sqrt (D (z.2 2) 0 (x i z)) + 1 + z.2 2 * x i z := by
      rw [add_assoc]
      exact add_pos (sqrt_pos.mpr hd) ht
    apply ContinuousAt.continuousWithinAt
    unfold smoothSecond smoothLog
    have dc : ContinuousAt (fun w : ChartSpace n ↦ D (w.2 2) 0 (x i w)) z := by
      unfold D
      fun_prop
    fun_prop (disch := positivity)
  have h := dominance ho hc (fun q : trials m ↦ fun z ↦ finLogLikelihood nigLog z.1 q.val)
    (fun q ↦ ((trial_continuous m q).comp continuous_fst).continuousOn)
  have hh : IsClosed {z : ChartSpace n | z.2 ∈ closure (coords '' trials m) ∧ z.2 3 = 0} :=
    (isClosed_closure.preimage continuous_snd).inter (isClosed_eq (by fun_prop) continuous_const)
  convert intersect h hh using 1
  ext z
  simp only [faceGraph, mem_inter_iff, S, L, mem_ofPred_eq, Subtype.forall, proxy, x]
  by_cases hz : z.2 3 = 0
  · simp only [hz]
    tauto
  · simp [hz]

theorem measurable_face (n : ℕ) : MeasurableSet {y : Fin n → ℝ |
    ∃ u : V, u ∈ closure (coords '' trials m) ∧ u 3 = 0 ∧ 0 < 1 + u 1 ∧
      (∀ i, 0 < 1 + u 2 * ((y i - u 0) / sqrt (1 + u 1))) ∧
      ∀ q ∈ trials m, finLogLikelihood nigLog y q ≤ ∑ i, proxy u (y i)} :=
  measurable_projection (face_sigma m n)

/-- A singleton at zero isolates Gaussian winners. Positive or negative
intervals isolate either orientation of the inverse Gaussian face. -/
theorem measurable_face_component (n : ℕ) (C : Set ℝ) (hc : IsSigmaCompact C) :
    MeasurableSet {y : Fin n → ℝ | ∃ u, Win m y u ∧ u 3 = 0 ∧ u 2 ∈ C} := by
  let A := faceGraph m n ∩ (fun z : ChartSpace n ↦ z.2 2) ⁻¹' C
  have ha : IsSigmaCompact A := by
    obtain ⟨K, hk, he⟩ := hc
    unfold A
    rw [← he, preimage_iUnion, inter_iUnion]
    exact isSigmaCompact_iUnion _ fun i ↦
      intersect (face_sigma m n) ((hk i).isClosed.preimage (by fun_prop))
  convert measurable_projection ha using 1
  ext y
  constructor
  · rintro ⟨u, ⟨p,hp,rfl,_⟩ | hu, h, hc'⟩
    · exact ((coords_pos hp.1).ne' h).elim
    · exact ⟨u,hu,hc'⟩
  · rintro ⟨u,hu,hc'⟩
    exact ⟨u,Or.inr hu,hu.2.1,hc'⟩

/-- The existence event for a branch includes its ties with other branches. -/
def WinBranch (y : Fin n → ℝ) (c : Component) := ∃ u, Win m y u ∧ component u = c

theorem winBranch_finite_iff (y : Fin n → ℝ) :
    WinBranch m y .finite ↔ ∃ p ∈ trials m, ∀ q ∈ trials m,
      finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y p := by
  constructor
  · rintro ⟨u, ⟨p,hp,_,hb⟩ | hu, h⟩
    · exact ⟨p,hp,hb⟩
    · simp only [component,hu.2.1,lt_self_iff_false,ite_false] at h
      split_ifs at h
  · rintro ⟨p,hp,hb⟩
    exact ⟨coords p,Or.inl ⟨p,hp,rfl,hb⟩,by simp [component,coords_pos hp.1]⟩

private theorem face_branch (n : ℕ) {c : Component} (hne : c ≠ .finite)
    (C : Set ℝ) (hc : IsSigmaCompact C)
    (he : ∀ u : V, u 3 = 0 → (component u = c ↔ u 2 ∈ C)) :
    MeasurableSet {y : Fin n → ℝ | WinBranch m y c} := by
  convert measurable_face_component m n C hc using 1
  ext y
  constructor
  · rintro ⟨u,hw,h⟩
    have hz : u 3 = 0 := by
      rcases hw with ⟨p,hp,rfl,_⟩ | hu
      · exact (hne (h.symm.trans (by simp [component,coords_pos hp.1]))).elim
      · exact hu.2.1
    exact ⟨u,hw,hz,(he u hz).mp h⟩
  · rintro ⟨u,hw,hz,h⟩
    exact ⟨u,hw,(he u hz).mpr h⟩

theorem measurable_branch (n : ℕ) (c : Component) :
    MeasurableSet {y : Fin n → ℝ | WinBranch m y c} := by
  have hσ {C : Set ℝ} (hc : IsOpen C) : IsSigmaCompact C := by
    let _ := hc.isLocallyClosed.locallyCompactSpace
    exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  cases c
  · simp_rw [winBranch_finite_iff]
    exact measurable_finite m n
  · apply face_branch m n (by decide) (Ioi 0) (hσ isOpen_Ioi)
    intro u hu
    rcases lt_trichotomy (u 2) 0 with h | h | h
    · simp [component,hu,h,h.not_gt]
    · simp [component,hu,h]
    · simp [component,hu,h]
  · apply face_branch m n (by decide) (Iio 0) (hσ isOpen_Iio)
    intro u hu
    rcases lt_trichotomy (u 2) 0 with h | h | h
    · simp [component,hu,h,h.not_gt]
    · simp [component,hu,h]
    · simp [component,hu,h,h.not_gt]
  · apply face_branch m n (by decide) {0} isCompact_singleton.isSigmaCompact
    intro u hu
    rcases lt_trichotomy (u 2) 0 with h | h | h
    · simp [component,hu,h,h.not_gt,h.ne]
    · simp [component,hu,h]
    · simp [component,hu,h,h.ne']

private theorem has_win (y : Fin n → ℝ) :
    (∃ u, Win m y u) ↔ (∃ p, (y,p) ∈ finiteGraph m n) ∨ (∃ u, (y,u) ∈ faceGraph m n) := by
  constructor
  · rintro ⟨u, ⟨p,hp,_,hb⟩ | h⟩
    · exact Or.inl ⟨p,hp,hb⟩
    · exact Or.inr ⟨u,h⟩
  · rintro (⟨p,hp,hb⟩ | ⟨u,h⟩)
    · exact ⟨coords p, Or.inl ⟨p,hp,rfl,hb⟩⟩
    · exact ⟨u, Or.inr h⟩

theorem measurable_win (n : ℕ) : MeasurableSet {y : Fin n → ℝ | ∃ u, Win m y u} := by
  simp_rw [has_win]
  exact (measurable_finite m n).union (measurable_face m n)

theorem measurable_coords : Measurable coords := by
  apply (WithLp.measurable_toLp 2 (Fin 4 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> dsimp [NIGNormalConeChart.center, variance, A, B] <;> fun_prop

theorem exists_rule : Nonempty (Rule m) := by
  classical
  choose f hf hw using fun n ↦ selector (finite_sigma m n)
  choose g hg hv using fun n ↦ selector (face_sigma m n)
  refine ⟨⟨fun n y ↦ if ∃ p, (y,p) ∈ finiteGraph m n then coords (f n y) else g n y,
    fun n ↦ Measurable.ite (measurable_projection (finite_sigma m n))
      (measurable_coords.comp (hf n)) (hg n), ?_⟩⟩
  intro n y hy
  split
  · next h =>
      have ht := hw n y h
      exact Or.inl ⟨_,ht.1,rfl,ht.2⟩
  · next h => exact Or.inr (hv n y (((has_win m y).mp hy).resolve_left h))

end Asymptotics.NIGNormalFit
