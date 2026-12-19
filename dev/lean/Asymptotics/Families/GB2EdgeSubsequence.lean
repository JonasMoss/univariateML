module

public import Asymptotics.Families.GB2EdgeContact
import Mathlib.Topology.Sequences
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Subsequence extraction for competitive GB2 widths and contacts

Once both ends of the width range are excluded, the width has a finite
positive cluster point. Along such a subsequence one fixed rank suffices
to bound the contact in units of that width.

## Deviations

These are deterministic implications. The contact statement assumes
fixed-rank convergence, sorted depths, and competition with the hard fit.
-/

@[expose] public section
open Set Filter Topology
namespace Asymptotics.GB2Edge

theorem positive_subseq {w : ℕ → ℝ} (hw : ∀ n, 0 < w n)
    (small : ∀ φ : ℕ → ℕ, StrictMono φ → Tendsto (w ∘ φ) atTop (𝓝 0) → False)
    (large : ∀ φ : ℕ → ℕ, StrictMono φ → Tendsto (w ∘ φ) atTop atTop → False) :
    ∃ W : ℝ, 0 < W ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (w ∘ φ) atTop (𝓝 W) := by
  have h : ¬ Tendsto w atTop atTop := large id strictMono_id
  rw [tendsto_atTop] at h
  obtain ⟨M,hM⟩ := not_forall.mp h
  have hf : ∃ᶠ n in atTop, w n ∈ Icc 0 M := by
    exact (not_eventually.mp hM).mono fun n hn ↦ ⟨(hw n).le, (not_le.mp hn).le⟩
  obtain ⟨W,hW,φ,hφ,tw⟩ := isCompact_Icc.tendsto_subseq' hf
  refine ⟨W,lt_of_le_of_ne hW.1 ?_,φ,hφ,tw⟩
  rintro rfl
  exact small φ hφ tw

theorem contact_subseq {N : ℕ → ℕ} {Y : ℕ → ℕ → ℝ} {u k w b c a : ℕ → ℝ}
    {C W : ℝ} {Z : ℕ → ℝ}
    (hu : ∀ᶠ n in atTop, 0 ≤ u n) (hk : ∀ᶠ n in atTop, 0 ≤ k n)
    (hwid : ∀ᶠ n in atTop, u n + k n = 1) (tw : Tendsto w atTop (𝓝 W)) (hW : 0 < W)
    (ha : ∀ᶠ n in atTop, 1 ≤ a n) (hord : ∀ᶠ n in atTop, MonotoneOn (Y n) (Iio (N n)))
    (hN : Tendsto N atTop atTop) (ty : ∀ j, Tendsto (fun n ↦ Y n j) atTop (𝓝 (Z j)))
    (tc : Tendsto c atTop (𝓝 C))
    (hfit : ∀ᶠ n in atTop, a n * (∑ i ∈ Finset.range (N n),
      penalty (u n) (k n) (Y n i / w n - b n)) ≤ w n * (b n + c n)) :
    ∃ B : ℝ, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (b ∘ φ) atTop (𝓝 B) := by
  obtain ⟨j,hj⟩ := exists_nat_gt (2 * W)
  have hwj := (tw.const_mul 2).eventually_lt_const hj
  have hU := (((ty j).div tw hW.ne').const_mul 2).add tc
  have hb : ∀ᶠ n in atTop, b n ∈ Icc (-C-1) (2 * (Z j / W) + C + 1) := by
    filter_upwards [hu,hk,hwid,tw.eventually_const_lt hW,ha,hord,
      hN.eventually (eventually_gt_atTop j),hwj,tc.eventually_lt_const
      (show C < C+1 by linarith), hU.eventually_lt_const
      (show 2 * (Z j / W) + C < 2 * (Z j / W) + C + 1 by linarith),hfit]
      with n hun hkn hsn hwn han hon hjn hwjn hcn hUn hfn
    obtain ⟨hl,hr⟩ := contact_bound hun hkn hsn hwn han hon hjn
      (by linarith only [hwjn]) hfn
    exact ⟨by linarith only [hl,hcn],hr.trans hUn.le⟩
  obtain ⟨B,_,φ,hφ,tb⟩ := isCompact_Icc.tendsto_subseq' hb.frequently
  exact ⟨B,φ,hφ,tb⟩

end Asymptotics.GB2Edge
end
