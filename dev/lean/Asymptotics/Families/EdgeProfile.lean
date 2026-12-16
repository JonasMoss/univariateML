module

public import Asymptotics.Families.EdgeLoss
public import Mathlib.Topology.Semicontinuity.Basic

set_option linter.style.header false

/-! # A finite window of the two-piece half limit

Normalize join and width by the last arrival s in the window. The first
mark u is also a ratio. The remaining costs C are fixed as s and u vary.
The hard trial at the first mark is represented by none.

## Deviations

We extend s by its positive part for a finite envelope on the whole plane.
The statistical interpretation only applies to s positive and ordered marks.
-/

@[expose] public section
open Set
noncomputable section
namespace Asymptotics.ThinEdge

@[ext] structure Trial where
  join : ℝ
  width : ℝ
  cap : join ≤ 1
  pos : 0 < width

def surplus (x : Trial) := x.join - x.width

def payoff (loss : ℝ → ℝ) (C : Trial → ℝ) (s u : ℝ) : Option Trial → ℝ
  | none => max s 0 * u
  | some x => max s 0 * surplus x - loss (max ((x.join - u) / x.width) 0) - C x

def value (loss : ℝ → ℝ) (C : Trial → ℝ) (s u : ℝ) :=
  ⨆ i : Option Trial, payoff loss C s u i

variable {loss d : ℝ → ℝ} {C : Trial → ℝ} {s u : ℝ}

theorem payoff_le (h : IdentifyingLoss loss d) (hC : ∀ x, 0 ≤ C x)
    (s u : ℝ) (i : Option Trial) : payoff loss C s u i ≤ value loss C s u := by
  refine le_ciSup (f := payoff loss C s u) ?_ i
  refine ⟨max (max s 0 * u) (max s 0), ?_⟩
  rintro _ ⟨_ | x, rfl⟩
  · exact le_max_left _ _
  refine le_trans ?_ (le_max_right _ _)
  have hs : surplus x ≤ 1 := (sub_le_self _ x.pos.le).trans x.cap
  exact ((sub_le_self _ (hC x)).trans (sub_le_self _ (h.nonneg _ (le_max_right _ _)))).trans
    (mul_le_of_le_one_right (le_max_right _ _) hs)

theorem value_eq (h : IdentifyingLoss loss d) (hC : ∀ x, 0 ≤ C x)
    {i : Option Trial} (hi : IsMaxOn (payoff loss C s u) univ i) :
    payoff loss C s u i = value loss C s u :=
  le_antisymm (payoff_le h hC s u i) (ciSup_le fun j ↦ hi (mem_univ j))

end Asymptotics.ThinEdge
