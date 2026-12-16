module

public import Asymptotics.Families.EdgeSampleWindow
public import Asymptotics.Families.EdgeClockReport

set_option linter.style.header false

/-! # Joint reports of the fit, first arrival and maximized contrast

The reporting map evaluates the likelihood field at a trial index. At
a maximizing index the regular contribution is the squared score divided
by twice its information.

## Deviations

The first depth is capped by the window. The identities require the
window to contain the first arrival and to represent the global winner.
-/

@[expose] public section

open Filter Set
namespace Asymptotics.ThinEdge.Trials

local notation "U" => unitInterval
local notation "E" => EuclideanSpace ℝ (Fin 1)

variable {T : Type*} [MetricSpace T] {L : ℝ → ℝ → ℝ} {c v I : ℝ}
  (q : Trials T c) (h : Family L c v) {Y w : ℕ → ℝ}

noncomputable def fullReport (z : (ℝ × C(T ⊕ U, ℝ)) × (T ⊕ U)) :=
  (q.report (z.1.1, z.2), z.1.1, z.1.2 z.2)

theorem fullReport_cont [CompactSpace T] : Continuous q.fullReport :=
  (q.report_cont.comp (continuous_fst.fst.prodMk continuous_snd)).prodMk
    (continuous_fst.fst.prodMk (continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd)))

private theorem branch_eq {i j : Option (ℝ × ℝ)} (hi : i ∈ feasible) (hj : j ∈ feasible)
    (hd : edgeJoin Y i = edgeJoin Y j) (ha : edgeWidth i = edgeWidth j) : i = j := by
  cases i with
  | none =>
    cases j with
    | none => rfl
    | some y => exact ((hj y rfl).ne ha).elim
  | some x =>
    cases j with
    | none => exact ((hi x rfl).ne' ha).elim
    | some y => exact congrArg some (Prod.ext hd ha)

theorem arrival_fullReport (hm : Monotone Y) (ht : Tendsto Y atTop atTop)
    (hp : 0 < Y 0) (hcap : Y 0 ≤ c * q.R) (hI : 0 < I) (z : E)
    {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) Y)
    (hu : ∀ j ∈ winners (L v) Y, j = i)
    (hc : q.Covers (edgeJoin Y i) (edgeWidth i) (z 0 / I)) :
    let p := q.arrivalPath h Y I z
    ∀ t, IsMaxOn p.2 univ t → q.fullReport (p, t) =
      ((edgeJoin Y i, edgeWidth i, z 0 / I, if edgeWidth i = 0 then 1 else 0),
        Y 0, criterion (L v) Y i + z 0 ^ 2 / (2 * I)) := by
  intro p t hmax
  have hr := q.arrival_report h hm ht hp hcap hI z hi hu hc t hmax
  have hy := q.arrival_depth h hm ht hp hcap I z
  refine Prod.ext hr (Prod.ext hy ?_)
  rw [hy, q.report_branch] at hr
  simp only [Prod.mk.injEq] at hr
  have hb := branch_eq (q.branch_feasible t) hi.1 hr.1 hr.2.1
  change (q.arrivalPath h Y I z).2 t = criterion (L v) Y i + z 0 ^ 2 / (2 * I)
  rw [q.arrival_value h hm ht hp hcap, hb, hr.2.2.1]
  field_simp
  ring

theorem clock_fullReport (hm : Monotone (clock w)) (ht : Tendsto (clock w) atTop atTop)
    (hp : 0 < clock w 0) (hcap : clock w 0 ≤ c * q.R) (hI : 0 < I) (z : E)
    {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) (clock w))
    (hu : ∀ j ∈ winners (L v) (clock w), j = i)
    (hc : q.Covers (edgeJoin (clock w) i) (edgeWidth i) (z 0 / I)) :
    let p := q.limit I (clockMarks c (augment c q.R (q.mark h)) w, z)
    ∀ t, IsMaxOn p.2 univ t → q.fullReport (p, t) =
      ((edgeJoin (clock w) i, edgeWidth i, z 0 / I, if edgeWidth i = 0 then 1 else 0),
        clock w 0, criterion (L v) (clock w) i + z 0 ^ 2 / (2 * I)) :=
  q.arrival_fullReport h hm ht hp hcap hI z hi hu hc

end Asymptotics.ThinEdge.Trials
