module

public import Asymptotics.Families.EdgeMomentGraph
import all Asymptotics.Families.EdgeClockReportCore
import all Asymptotics.Families.EdgeFullReport

set_option linter.style.header false

/-! # Limiting reports with vanishing regular coordinate

At zero tolerance the comparison for each pair of edge coordinates
uses a representative with regular coordinate zero. Covering the
infinite winner therefore suffices to recover the edge criterion,
including the hard decision, with no Gaussian contribution to the gain.

## Deviations

The limit uses the same product law as the unconstrained fit. The
reported quantities depend only on the spacings. The infinite winner
must be unique almost surely.
-/

@[expose] public section

open MeasureTheory Filter
open scoped ENNReal

namespace Asymptotics.ThinEdge

local notation "E" => EuclideanSpace ℝ (Fin 1)
local notation "W" => (ℕ → ℝ) × E

noncomputable def momentResult (loss : ℝ → ℝ) (a : (ℕ → ℝ) → Option (ℝ × ℝ))
    (p : W) : (ℝ × ℝ × ℝ × ℝ) × ℝ × ℝ :=
  ((edgeJoin (clock p.1) (a p.1), edgeWidth (a p.1), 0, if edgeWidth (a p.1) = 0 then 1 else 0),
    clock p.1 0, criterion loss (clock p.1) (a p.1))

variable {L : ℝ → ℝ → ℝ} {c v I : ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Family.momentResult_meas (h : Family L c v) (hmeas : Measurable (edgeResult a I)) :
    Measurable (momentResult (L v) a) := by
  have hm := (h.fullResult_meas hmeas).comp
    (show Measurable (fun p : W ↦ (p.1, (0 : E))) from measurable_fst.prodMk measurable_const)
  unfold momentResult
  simpa [Function.comp_def, fullResult, edgeResult] using hm

namespace Trials

variable {T : Type*} [MetricSpace T] (q : Trials T c) (h : Family L c v) {Y : ℕ → ℝ}

theorem arrival_momentReport (hm : Monotone Y) (ht : Tendsto Y atTop atTop)
    (hp : 0 < Y 0) (hcap : Y 0 ≤ c * q.R) (z : E)
    {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) Y)
    (hu : ∀ j ∈ winners (L v) Y, j = i)
    (hc : q.Covers (edgeJoin Y i) (edgeWidth i) (z 0 / I)) :
    let p := q.arrivalPath h Y I z
    ∀ t, q.momentWin 0 p t → q.fullReport (p, t) =
      ((edgeJoin Y i, edgeWidth i, 0, if edgeWidth i = 0 then 1 else 0),
        Y 0, criterion (L v) Y i) := by
  intro p t hwin
  obtain ⟨u, hu', _⟩ := q.covers_branch hi.1 hc
  obtain ⟨w, hd, ha, hw, hle⟩ := hwin.2 u
  have hr := hwin.1
  have hy : p.1 = Y 0 := q.arrival_depth h hm ht hp hcap I z
  simp only [hy, q.report_branch, hu', abs_nonpos_iff] at hd ha hw hr
  have he := branch_eq (q.branch_feasible w) hi.1 hd ha
  have hv := q.arrival_value h hm ht hp hcap I z
  change (q.arrivalPath h Y I z).2 w ≤ (q.arrivalPath h Y I z).2 t at hle
  simp only [hv, he, hw, hr, mul_zero, add_zero, zero_pow (by decide : 2 ≠ 0), zero_div,
    sub_zero] at hle
  have hb := hu (q.branch t) ⟨q.branch_feasible t, fun _ hj ↦ (hi.2 hj).trans hle⟩
  unfold fullReport
  simp [p, q.arrival_depth h hm ht hp hcap, q.report_branch, hv, hb, hr]

end Trials

theorem Family.moment_window (h : Family L c v)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    (hmeas : Measurable (edgeResult a I)) {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ (B₀ : ℝ) (h₀ : 0 < B₀), ∃ δ₀ > 0,
      ∀ {B δ : ℝ} (hB : B₀ ≤ B) (hd : 0 < δ) (_ : δ ≤ δ₀) (hdB : δ ≤ B),
        let q := boxTrials h.peak (h₀.trans_le hB) hd hdB
        limitLaw I {p | ¬ ∀ t, q.momentWin 0 (q.arrivalPath h (clock p.1) I p.2) t →
          q.fullReport (q.arrivalPath h (clock p.1) I p.2, t) = momentResult (L v) a p} ≤ ε :=
  h.limit_window_data hw hmeas hε
    (fun q p ↦ ∀ t, q.momentWin 0 (q.arrivalPath h (clock p.1) I p.2) t →
      q.fullReport (q.arrivalPath h (clock p.1) I p.2, t) = momentResult (L v) a p)
    (fun q p hm ht hp hc hi hu ↦ q.arrival_momentReport h hm ht hp hc p.2 hi hu)

end Asymptotics.ThinEdge
