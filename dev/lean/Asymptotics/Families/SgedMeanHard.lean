module

public import Asymptotics.Families.SgedDataRace
public import Asymptotics.Families.GedMovingSelection

set_option linter.style.header false

/-! # First endpoint depths and the best uniform fit at fixed mean

Each depth is the minimum over the observations of the scaled distance
from the corresponding endpoint. The shorter of those distances fixes
the maximal contraction of a uniform interval centered at one half.

## Deviations

The sample is standardized to the unit interval. For degenerate samples
the log of zero is totalized. Only positive covering lengths are used in
the eventual likelihood identity on good paths.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment
open SgedFree (row)
open SgedData (depth depth_eq)

variable {n : ℕ} {w : Path}

noncomputable def hardReport (y : Fin n → ℝ) : (ℝ × ℝ) × ℝ :=
  ((⨅ i, depth true n (y i), ⨅ i, depth false n (y i)),
    -(n : ℝ) * Real.log (BhattCover.length true (1/2) y))

noncomputable def hardResult (w : Path) : (ℝ × ℝ) × ℝ :=
  ((base false w true,base false w false),2 * min (base false w true) (base false w false))

theorem hardReport_meas (n : ℕ) : Measurable (hardReport (n := n)) := by
  have hd (b : Bool) : Measurable fun y : Fin n → ℝ ↦ ⨅ i, depth b n (y i) := by
    refine Measurable.iInf fun i ↦ ?_
    cases b <;> simp only [depth, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  exact ((hd true).prodMk (hd false)).prodMk
    ((BhattCover.length_measurable true (1/2) n).log.const_mul _)

theorem hardReport_perm (y : Fin n → ℝ) (π : Equiv.Perm (Fin n)) :
    hardReport (y ∘ π) = hardReport y := by
  simp only [hardReport, Function.comp_apply, BhattCover.length_perm,
    π.iInf_comp (g := fun i ↦ depth true n (y i)),
    π.iInf_comp (g := fun i ↦ depth false n (y i))]

theorem hardResult_meas : Measurable hardResult := by
  have hl := BhattSelector.base_measurable false true
  have hr := BhattSelector.base_measurable false false
  exact (hl.prodMk hr).prodMk ((hl.min hr).const_mul _)

private theorem first_limit (hw : Good w) (b : Bool) :
    Tendsto (fun n ↦ ⨅ i, depth b n (row w n i)) atTop (𝓝 (base false w b)) := by
  apply (start_limit hw false b).congr'
  filter_upwards [eventually_gt_atTop (BhattSigns.first w.1 b)] with n hn
  let k : Fin n := ⟨_,hn⟩
  let : Nonempty (Fin n) := ⟨k⟩
  apply le_antisymm
  · refine le_ciInf fun i ↦ ?_
    rw [depth_eq]
    exact GedMoving.first_le_mark hw b hn i.isLt
  · refine (ciInf_le (Finite.bddBelow_range _) k).trans ?_
    rw [depth_eq]
    exact (GedMoving.first_mark hw n b).le

theorem hardReport_limit (hw : Good w) :
    Tendsto (fun n ↦ hardReport (row w n)) atTop (𝓝 (hardResult w)) := by
  have hmin : base true w true = min (base false w true) (base false w false) := by
    apply le_antisymm
    · exact le_min (BhattDepth.arrival_mono hw.2 (Nat.zero_le _))
        (BhattDepth.arrival_mono hw.2 (Nat.zero_le _))
    · cases h : w.1 0
      · exact (min_le_right _ _).trans (BhattDepth.arrival_mono hw.2 (BhattSigns.first_le h))
      · exact (min_le_left _ _).trans (BhattDepth.arrival_mono hw.2 (BhattSigns.first_le h))
  refine ((first_limit hw true).prodMk_nhds (first_limit hw false)).prodMk_nhds ?_
  rw [← hmin, two_mul]
  exact (GedMovingGain.hardValue_limit true hw tendsto_id).congr'
    (GedMovingSelection.hard_eq true hw)

end Asymptotics.SgedMean
