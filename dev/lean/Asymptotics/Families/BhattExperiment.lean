module

public import Asymptotics.Families.BhattSigns
public import Asymptotics.Families.BhattDepth
public import Asymptotics.Families.LeftEMGEdgeWinner

set_option linter.style.header false

/-! # Bhattacharjee smoothing at a uniform truth

Each trial records the additional inward displacements from the best
hard interval and the common noise width, all in units of the true
interval length divided by sample size. Positive marks label the left
edge. Holding the centre restricts displacements to the diagonal.

## Deviations

The hard trial is represented by zero. The finite chart restricts the
total contraction. Entry from a global fit is a separate question.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology

namespace Asymptotics.BhattExperiment
open BhattRace BhattDepth BhattSigns LeftEMGEdgeRace

abbrev Point := (ℝ × ℝ) × ℝ

def Good (w : Path) := BhattSigns.good w.1 ∧ w.2 ∈ LeftEMGEdgeUnique.good

theorem good_ae : ∀ᵐ w ∂law, Good w := by
  have h := LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae
  exact ((measurePreserving_fst (μ := signs)).quasiMeasurePreserving.ae
    BhattSigns.good_ae).and ((measurePreserving_snd (μ := signs)).quasiMeasurePreserving.ae h)

def smooth (held : Bool) : Set Point := {p | 0 < p.2 ∧ (held = true → p.1.1 = p.1.2)}

def side (d : ℝ × ℝ) (b : Bool) := if b then d.1 else d.2

noncomputable def total (d : ℝ × ℝ) := d.1 + d.2

noncomputable def anchor (held : Bool) (s : ℕ → Bool) (b : Bool) :=
  if held then 0 else first s b

noncomputable def base (held : Bool) (w : Path) (b : Bool) :=
  arrival w.2 (anchor held w.1 b)

noncomputable def start (held : Bool) (w : Path) (n : ℕ) (b : Bool) :=
  depth n (anchor held w.1 b) w.2

noncomputable def hard (held : Bool) (w : Path) (n : ℕ) :=
  start held w n true + start held w n false

noncomputable def offset (held : Bool) (w : Path) (n : ℕ) (p : Point) (b : Bool) :=
  start held w n b + side p.1 b

def chart (held : Bool) (w : Path) (n : ℕ) : Set Point :=
  {p ∈ smooth held | hard held w n + total p.1 ≤ (n : ℝ) / 4096}

noncomputable def drift (n : ℕ) (b d : ℝ) :=
  -(n : ℝ) * log (1 - d / (n - b))

noncomputable def gap (held : Bool) (w : Path) (i : ℕ) :=
  arrival w.2 i - base held w (w.1 i)

noncomputable def penalty (held : Bool) (w : Path) (p : Point) (i : ℕ) :=
  loss ((gap held w i - side p.1 (w.1 i)) / p.2)

noncomputable def limit (held : Bool) (w : Path) (p : Point) :=
  if 0 < p.2 then total p.1 - ∑' i, penalty held w p i else 0

theorem start_limit {w : Path} (hw : Good w) (held b : Bool) :
    Tendsto (fun n ↦ start held w n b) atTop (𝓝 (base held w b)) :=
  depth_limit hw.2 _

theorem summable {w : Path} (hw : Good w) (held : Bool) {p : Point} (hp : 0 < p.2) :
    Summable (penalty held w p) := by
  obtain ⟨C,_,_,hC⟩ := lower hw.2
  let B := max (base held w true + p.1.1) (base held w false + p.1.2)
  have h (i : ℕ) : 1 / 10 * (i : ℝ) - (C + B) ≤ gap held w i - side p.1 (w.1 i) := by
    unfold gap side
    cases w.1 i
    · simp only [Bool.false_eq_true, ↓reduceIte]
      linarith [hC i, show base held w false + p.1.2 ≤ B from le_max_right _ _]
    · simp only [↓reduceIte]
      linarith [hC i, show base held w true + p.1.1 ≤ B from le_max_left _ _]
  unfold penalty
  simpa only [sub_zero] using
    LeftEMGEdgePenalty.loss_kernel.summable (by norm_num : (0 : ℝ) < 1 / 10) h 0 hp

end Asymptotics.BhattExperiment
