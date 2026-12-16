module

public import Asymptotics.Families.EdgeTrials
public import Asymptotics.Families.EdgeHardContact

set_option linter.style.header false

/-! # Reporting maximizing trials in the capped window

The reported coordinates are join, width, log-scale coordinate and the
indicator of zero width. A positive-width trial reports the indexed join.
The hard trial reports the capped first depth, the best feasible join at
the given scale even when the window contains no observation.

## Deviations

An exact global maximizer is represented only when its coordinates are
covered by the trial space. The representation assumes a nonempty sample
of positive observations and a strictly increasing broad loss. Trial
indices need not be unique.
-/

@[expose] public section

open Set MeasureTheory
namespace Asymptotics.ThinEdge.Trials

local notation "U" => unitInterval
variable {T : Type*} [MetricSpace T]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}

variable (q : Trials T c)

noncomputable def report (p : ℝ × (T ⊕ U)) : ℝ × ℝ × ℝ × ℝ :=
  Sum.elim (fun t ↦ (q.D t, q.A t, q.η t 0, 0)) (fun t ↦ (p.1, 0, q.κ t 0, 1)) p.2

@[simp] theorem report_inl (y : ℝ) (t : T) :
    q.report (y, .inl t) = (q.D t, q.A t, q.η t 0, 0) := rfl

@[simp] theorem report_inr (y : ℝ) (t : U) :
    q.report (y, .inr t) = (y, 0, q.κ t 0, 1) := rfl

theorem report_cont : Continuous q.report := by
  apply Homeomorph.prodSumDistrib.symm.comp_continuous_iff'.mp
  apply continuous_sum_dom.mpr
  have hcoord := PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0
  constructor
  · exact (q.D.continuous.comp continuous_snd).prodMk
      ((q.A.continuous.comp continuous_snd).prodMk
        ((hcoord.comp (q.η.continuous.comp continuous_snd)).prodMk continuous_const))
  · exact continuous_fst.prodMk (continuous_const.prodMk
      ((hcoord.comp (q.κ.continuous.comp continuous_snd)).prodMk continuous_const))

theorem report_hard_iff (p : ℝ × (T ⊕ U)) :
    (q.report p).2.2.2 = 1 ↔ (q.report p).2.1 = 0 := by
  rcases p with ⟨y, t | t⟩
  · simp [(q.widths t).ne']
  · simp

def Covers (D A r : ℝ) : Prop :=
  (∃ t, q.D t = D ∧ q.A t = A ∧ q.η t 0 = r) ∨
    (D ≤ c * q.R ∧ A = 0 ∧ ∃ t, q.κ t 0 = r)

variable (h : Family L c v) (s : IIDSample P ν) (hφ : Continuous φ)

theorem actual_report (n : ℕ) (ω : Ω) (t : T ⊕ U) :
    let z := q.actual h s hφ n ω
    let p := q.report (z.1, t)
    z.2 t = heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) p.1 p.2.1 p.2.2.1 := by
  cases t <;> rfl

theorem report_feasible (n : ℕ) {ω : Ω} (hx : ∀ i, 0 < s.obs i ω) (t : T ⊕ U) :
    let p := q.report ((q.actual h s hφ n ω).1, t)
    Admissible (depths s c n ω) p.1 p.2.1 ∧ p.1 ≤ c * q.R := by
  cases t with
  | inl t => exact ⟨⟨(q.widths t).le, fun ha ↦ ((q.widths t).ne' ha).elim⟩, q.cap t⟩
  | inr t =>
    have hy := capDepth_least s h.peak q.pos n hx
    exact ⟨⟨le_rfl, fun _ i ↦ hy.2 (mem_insert_of_mem _ (mem_range_self i))⟩,
      hy.2 (mem_insert _ _)⟩

include h in
theorem hard_optimal (hm : StrictMonoOn φ (Ici 0)) {n : ℕ} (hn : 0 < n)
    {ω : Ω} (hx : ∀ i, 0 < s.obs i ω) {D : ℝ} (hD : D ≤ c * q.R)
    (hf : Admissible (depths s c n ω) D 0) (r : ℝ) :
    let x := fun i : Fin n ↦ s.obs i ω
    let Y := capDepth s c q.R n ω
    Admissible (depths s c n ω) Y 0 ∧ Y ≤ c * q.R ∧
      (D = Y ∨ heldGain (L v) φ c x D 0 r < heldGain (L v) φ c x Y 0 r) := by
  intro x Y
  have hy := capDepth_least s h.peak q.pos n hx
  have hle (i : Fin n) : Y ≤ depths s c n ω i := hy.2 (mem_insert_of_mem _ (mem_range_self i))
  refine ⟨⟨le_rfl, fun _ ↦ hle⟩, hy.2 (mem_insert _ _), ?_⟩
  have hdy : D ≤ Y := by
    change D ≤ capDepth s c q.R n ω
    rcases hy.1 with he | ⟨i, hi⟩
    · exact hD.trans_eq he.symm
    · exact (hf.2 rfl i).trans_eq hi
  obtain ⟨m, hmin⟩ := (finite_range (depths s c n ω)).isCompact.exists_isLeast
    (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn⟩⟩)
  obtain ⟨j, hj⟩ := hmin.1
  have hym : Y ≤ m := (hle j).trans_eq hj
  exact hdy.eq_or_lt.imp_right (fun hd ↦ hard_strict h.peak hm hmin r (hdy.trans hym) hym hd)

/-- A covered global maximizer has an exact representative in the
continuous field, preserving the zero-width indicator and all coordinates. -/
theorem max_of_global (hm : StrictMonoOn φ (Ici 0)) {n : ℕ} (hn : 0 < n)
    {ω : Ω} (hx : ∀ i, 0 < s.obs i ω) {D A r : ℝ} (hf : Admissible (depths s c n ω) D A)
    (hc : q.Covers D A r) (hmax : ∀ d a t, Admissible (depths s c n ω) d a →
      heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) d a t ≤
        heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) D A r) :
    ∃ t, IsMaxOn (q.actual h s hφ n ω).2 univ t ∧
      q.report ((q.actual h s hφ n ω).1, t) = (D, A, r, if A = 0 then 1 else 0) := by
  have hex : ∃ t, q.report ((q.actual h s hφ n ω).1, t) =
      (D, A, r, if A = 0 then 1 else 0) := by
    rcases hc with ⟨t, rfl, rfl, rfl⟩ | ⟨hd, rfl, t, rfl⟩
    · exact ⟨.inl t, by simp [(q.widths t).ne']⟩
    · obtain ⟨hy, _, he⟩ := q.hard_optimal h s hm hn hx hd hf (q.κ t 0)
      have hD := he.resolve_right (not_lt_of_ge (hmax _ _ _ hy))
      exact ⟨.inr t, by simp [hD, actual]⟩
  obtain ⟨t, ht⟩ := hex
  refine ⟨t, ?_, ht⟩
  intro u _
  change (q.actual h s hφ n ω).2 u ≤ (q.actual h s hφ n ω).2 t
  rw [q.actual_report h s hφ n ω u, q.actual_report h s hφ n ω t, ht]
  exact hmax _ _ _ (q.report_feasible h s hφ n hx u).1

end Asymptotics.ThinEdge.Trials
