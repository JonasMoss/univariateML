module

public import Asymptotics.Families.GenBetaRidgeLevel
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Number of separated blocks in the central scan window

Trim ten log-log units at either end and reserve sixty log-log units
as a gap after every full block. The gaps, the trimmed ends and the
unfilled final interval together cost a vanishing fraction of log n.

## Deviations

These statements concern only the deterministic lengths. The probability
of excursions on the omitted intervals needs a separate estimate.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def blockCount (n : ℕ) :=
  ⌊(log n - 20 * log (log n)) / (blockLength n + 60 * log (log n))⌋₊

theorem block_ratio : Tendsto (fun n : ℕ ↦ blockLength n / log n) atTop (𝓝 0) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  simpa only [Function.comp_def, blockLength, Real.rpow_ofNat, Real.rpow_one] using
    (isLittleO_log_rpow_rpow_atTop 2 (show (0 : ℝ) < 1 by norm_num)).tendsto_div_nhds_zero.comp
      hlog

private def slots (n : ℕ) := (log n - 20 * log (log n)) / (blockLength n + 60 * log (log n))

private theorem slots_fraction :
    Tendsto (fun n : ℕ ↦ slots n * (blockLength n / log n)) atTop (𝓝 1) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n : ℕ ↦ log (log n) / log n) atTop (𝓝 0) := by
    simpa only [Function.comp_def, Real.rpow_one] using
      (isLittleO_log_rpow_atTop (show (0 : ℝ) < 1 by norm_num)).tendsto_div_nhds_zero.comp hlog
  have h := ((ht.const_mul 20).const_sub 1).div
    ((radius_atTop.const_div_atTop 60).const_add 1) (by norm_num)
  simp only [mul_zero, sub_zero, add_zero, div_one] at h
  refine h.congr' ?_
  filter_upwards [hlog.eventually (eventually_gt_atTop 0),
    radius_atTop.eventually (eventually_gt_atTop 0)] with n hn hr
  change 0 < log n at hn
  unfold radius at hr
  simp only [Pi.div_apply, slots, radius, blockLength]
  field_simp

private theorem slots_top : Tendsto slots atTop atTop := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n : ℕ ↦ blockLength n / log n) atTop (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨block_ratio, ?_⟩
    filter_upwards [hlog.eventually (eventually_gt_atTop 0),
      blockLength_top.eventually (eventually_gt_atTop 0)] with n hn hb
    exact div_pos hb hn
  refine (slots_fraction.pos_mul_atTop one_pos (tendsto_inv_nhdsGT_zero.comp ht)).congr' ?_
  filter_upwards [ht.eventually self_mem_nhdsWithin] with n hn
  exact mul_inv_cancel_right₀ (show 0 < blockLength n / log n from hn).ne' _

theorem blockCount_top : Tendsto blockCount atTop atTop :=
  tendsto_nat_floor_atTop.comp slots_top

theorem blockCount_bounds :
    ∀ᶠ n : ℕ in atTop,
      (blockCount n : ℝ) * (blockLength n + 60 * log (log n)) ≤ log n - 20 * log (log n) ∧
        log n - 20 * log (log n) <
          ((blockCount n : ℝ) + 1) * (blockLength n + 60 * log (log n)) := by
  filter_upwards [slots_top.eventually (eventually_ge_atTop 0),
    radius_atTop.eventually (eventually_gt_atTop 0),
    blockLength_top.eventually (eventually_gt_atTop 0)] with n hn hr hb
  have hd : 0 < blockLength n + 60 * log (log n) := by unfold radius at hr; positivity
  exact ⟨(le_div_iff₀ hd).mp (Nat.floor_le hn), (div_lt_iff₀ hd).mp (Nat.lt_floor_add_one _)⟩

theorem block_fraction :
    Tendsto (fun n : ℕ ↦ (blockCount n : ℝ) * (blockLength n / log n)) atTop (𝓝 1) := by
  have h := (tendsto_nat_floor_div_atTop.comp slots_top).mul slots_fraction
  rw [one_mul] at h
  refine h.congr' ?_
  filter_upwards [slots_top.eventually (eventually_gt_atTop 0)] with n hn
  change (⌊slots n⌋₊ : ℝ) / slots n * (slots n * _) = _
  rw [← mul_assoc, div_mul_cancel₀ _ hn.ne']
  rfl

#print axioms blockCount_top
#print axioms block_ratio
#print axioms block_fraction

end
end Asymptotics.GenBetaRidge
end
