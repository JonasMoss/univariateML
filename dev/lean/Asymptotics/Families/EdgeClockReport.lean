module

public import Asymptotics.Families.EdgeClockReportCore
public import Asymptotics.Families.EdgeRaceMarks

set_option linter.style.header false

/-! # Reports of maximizing trials on the exponential clock

## Deviations

These are pathwise identities on windows containing the first arrival.
The maximizing report also requires the window to cover the winner and
the optimal regular coordinate.
-/

public section

open Filter Set
namespace Asymptotics.ThinEdge.Trials

local notation "E" => EuclideanSpace ℝ (Fin 1)

variable {T : Type*} [MetricSpace T] {L : ℝ → ℝ → ℝ} {c v : ℝ}
  (q : Trials T c) (h : Family L c v) {w : ℕ → ℝ}

theorem clock_value (hm : Monotone (clock w)) (ht : Tendsto (clock w) atTop atTop)
    (hp : 0 < clock w 0) (hcap : clock w 0 ≤ c * q.R) (I : ℝ) (z : E) :
    let p := q.limit I (clockMarks c (augment c q.R (q.mark h)) w, z)
    p.1 = clock w 0 ∧ ∀ t, p.2 t = criterion (L v) (clock w) (q.branch t) +
      z 0 * q.regular t - I * (q.regular t) ^ 2 / 2 :=
  ⟨q.arrival_depth h hm ht hp hcap I z, q.arrival_value h hm ht hp hcap I z⟩

theorem clock_report (hm : Monotone (clock w)) (ht : Tendsto (clock w) atTop atTop)
    (hp : 0 < clock w 0) (hcap : clock w 0 ≤ c * q.R) {I : ℝ} (hI : 0 < I) (z : E)
    {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) (clock w))
    (hu : ∀ j ∈ winners (L v) (clock w), j = i)
    (hc : q.Covers (edgeJoin (clock w) i) (edgeWidth i) (z 0 / I)) :
    let p := q.limit I (clockMarks c (augment c q.R (q.mark h)) w, z)
    ∀ t, IsMaxOn p.2 univ t → q.report (p.1, t) =
      (edgeJoin (clock w) i, edgeWidth i, z 0 / I, if edgeWidth i = 0 then 1 else 0) :=
  q.arrival_report h hm ht hp hcap hI z hi hu hc

end Asymptotics.ThinEdge.Trials
