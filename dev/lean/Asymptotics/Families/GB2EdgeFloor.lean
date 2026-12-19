module

public import Asymptotics.Families.GB2EdgeLaw
import Mathlib.Analysis.Normed.Group.FunctionSeries
import Mathlib.Topology.Semicontinuity.Defs

set_option linter.style.header false

/-! # Continuous trial scores on the whole spacing space

A linear lower bound on the centered marks keeps the penalty series
uniformly summable even on exceptional paths. A ceiling on the score
then makes the supremum over all trials finite and lower semicontinuous.

## Deviations

These auxiliary modifications need only agree with the original
experiment near one spacing at a time, at sufficiently large cutoffs.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def floored (L : ℕ) (x : Path) (i : ℕ) :=
  max (marks x i - marks x 0) ((i : ℝ) / 2 - L)

theorem floored_zero (L : ℕ) (x : Path) : floored L x 0 = 0 := by
  simp [floored]

private theorem continuous_cost (L : ℕ) (p : Trial) (i : ℕ) :
    Continuous (fun x ↦ penalty p.u p.k (floored L x i / p.w - p.b)) := by
  have hc : Continuous (penalty p.u p.k) := by
    apply continuous_iff_continuousAt.mpr
    intro z
    apply tendsto_nhds_iff_seq_tendsto.mpr
    intro a ha
    exact penalty_limit (fun _ ↦ p.left) (fun _ ↦ p.right) (by rw [p.unit]; norm_num)
      tendsto_const_nhds tendsto_const_nhds ha
  apply hc.comp
  unfold floored marks OrderedArrivals.times
  fun_prop

theorem continuous_floored (L : ℕ) (q : Option Trial) :
    Continuous (fun x ↦ limit (floored L x) q) := by
  cases q with
  | none => exact continuous_const
  | some p =>
    simp only [limit, score, floored_zero, sub_zero]
    apply continuous_const.sub
    let B := p.b + (L:ℝ) / p.w
    have hw := p.pos
    apply continuous_tsum (continuous_cost L p)
      ((summable_exp_nat_mul_iff.mpr (show -(1 / 2 / p.w) < 0 by
        exact neg_lt_zero.mpr (by positivity))).mul_left
          ((1 + penalty p.u p.k (-B)) * exp B))
    intro i x
    rw [Real.norm_of_nonneg (penalty_nonneg p.left p.right _)]
    have h := div_le_div_of_nonneg_right
      (show (i:ℝ)/2 - L ≤ floored L x i from le_max_right _ _) hw.le
    rw [sub_div] at h
    have hb : (i:ℝ)/2/p.w - B ≤ floored L x i / p.w - p.b := by unfold B; linarith
    refine (penalty_anti p.left p.right hb).trans ?_
    convert penalty_shift_bound p.left p.right p.unit B
      (show 0 ≤ (i:ℝ)/2/p.w by positivity) using 2
    congr 1
    ring

def capped (L m : ℕ) (x : Path) :=
  ⨆ q : Option Trial, min (limit (floored L x) q) (m:ℝ)

theorem le_capped (L m : ℕ) (x : Path) (q : Option Trial) :
    min (limit (floored L x) q) (m:ℝ) ≤ capped L m x :=
  le_ciSup (f := fun q ↦ min (limit (floored L x) q) (m:ℝ))
    ⟨m, by rintro _ ⟨q,rfl⟩; exact min_le_right _ _⟩ q

theorem capped_lsc (L m : ℕ) : LowerSemicontinuous (capped L m) := by
  intro x a ha
  obtain ⟨q,hq⟩ : ∃ q, a < min (limit (floored L x) q) (m:ℝ) := by
    by_contra! hle
    exact ha.not_ge (ciSup_le hle)
  filter_upwards [((continuous_floored L q).min continuous_const).continuousAt.eventually
    (lt_mem_nhds hq)] with y hy
  exact lt_of_lt_of_le hy (le_capped L m y q)

end
end Asymptotics.GB2Edge
end
