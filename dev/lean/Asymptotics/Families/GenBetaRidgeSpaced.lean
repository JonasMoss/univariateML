module

public import Asymptotics.Families.GenBetaRidgeResult
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # A separated grid in the central scan window

Space the log powers by ten log-log units. The gap exceeds the width
needed to separate the associated observation bands, while the grid
retains enough points for rare events of probability exp(-19 ℓ / 20).

## Deviations

The grid is deterministic. The statements concern separation and
cardinality alone, with no probabilistic assumptions.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def spacedCount (n : ℕ) : ℕ := ⌊log n / (10 * radius n)⌋₊ - 2

def spacedPower (n : ℕ) (i : Fin (spacedCount n)) : ℝ :=
  exp (10 * radius n * (i.val + 1 : ℝ))

private theorem spaced_bounds :
    ∀ᶠ n : ℕ in atTop, 0 < radius n ∧ 0 < log n ∧ 0 < spacedCount n ∧
      log n ≤ 20 * radius n * spacedCount n ∧
      10 * radius n * (spacedCount n + 2 : ℝ) ≤ log n := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n : ℕ ↦ radius n / log n) atTop (𝓝 0) := by
    simpa only [Function.comp_def, rpow_one, radius] using
      (isLittleO_log_rpow_atTop (show (0 : ℝ) < 1 by norm_num)).tendsto_div_nhds_zero.comp hlog
  filter_upwards [radius_atTop.eventually (eventually_gt_atTop 0),
    hlog.eventually (eventually_gt_atTop 0),
    ht.eventually (gt_mem_nhds (show (0 : ℝ) < 1 / 60 by norm_num))] with n hr hl hs
  change 0 < log n at hl
  have hg : 60 * radius n ≤ log n := by linarith [(div_lt_iff₀ hl).mp hs]
  have h₁ : 0 < 10 * radius n := by positivity
  let k := ⌊log n / (10 * radius n)⌋₊
  have hk : 6 ≤ k := by
    apply Nat.le_floor
    rw [le_div_iff₀ h₁]
    norm_num
    linarith
  have he : (spacedCount n : ℝ) = k - (2:ℝ) := by
    change ((k - 2 : ℕ) : ℝ) = _
    rw [Nat.cast_sub (by omega)]
    norm_num
  have hlo : log n < (k+1 : ℝ) * (10 * radius n) :=
    (div_lt_iff₀ h₁).mp (Nat.lt_floor_add_one _)
  have hhi : (k:ℝ) * (10 * radius n) ≤ log n :=
    (le_div_iff₀ h₁).mp (Nat.floor_le (div_nonneg hl.le h₁.le))
  refine ⟨hr,hl,show 0 < k - 2 by omega,?_⟩
  rw [he]
  constructor <;> linarith

theorem spaced :
    ∀ᶠ n : ℕ in atTop, 0 < spacedCount n ∧
      (∀ i, spacedPower n i ∈ powers n) ∧
      ∀ i j, i < j → (log n)^4 * spacedPower n i ≤ spacedPower n j := by
  filter_upwards [spaced_bounds] with n hn
  obtain ⟨hr,hl,hc,_,hu⟩ := hn
  refine ⟨hc,fun i ↦ ?_,fun i j hij ↦ ?_⟩
  · refine ⟨10 * radius n * (i.val + 1 : ℝ), ?_, rfl⟩
    change 10 * radius n ≤ _ ∧ _ ≤ log n - 10 * radius n
    have hi : (i.val:ℝ) + 1 ≤ spacedCount n := by exact_mod_cast i.isLt
    constructor
    · exact le_mul_of_one_le_right (by positivity) (by simp)
    linarith [mul_le_mul_of_nonneg_left hi hr.le]
  have he : exp (4 * radius n) = (log n)^4 := by
    simpa using (exp_nat_mul (radius n) 4).trans
      (congrArg (fun x : ℝ ↦ x ^ 4) (exp_log hl))
  have hi : (i.val:ℝ) + 1 ≤ j.val := by exact_mod_cast (show i.val + 1 ≤ j.val from hij)
  rw [← he, spacedPower, spacedPower, ← exp_add, exp_le_exp]
  linarith [mul_le_mul_of_nonneg_left hi hr.le]

theorem spaced_ratio :
    Tendsto (fun n : ℕ ↦ exp (19 / 20 * radius n) / spacedCount n) atTop (𝓝 0) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n : ℕ ↦ 20 * (radius n / (log n)^(1/20:ℝ))) atTop (𝓝 0) := by
    simpa only [Function.comp_def, radius, mul_zero] using
      ((isLittleO_log_rpow_atTop (show (0:ℝ)<1/20 by norm_num)).tendsto_div_nhds_zero.comp
        hlog).const_mul 20
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ by positivity) ?_
  filter_upwards [spaced_bounds] with n hn
  obtain ⟨hr,hl,hc,hlo,_⟩ := hn
  rw [← mul_div_assoc, div_le_div_iff₀ (by positivity) (by positivity),
    rpow_def_of_pos hl, ← exp_add]
  change exp (19 / 20 * radius n + radius n * (1/20)) ≤ _
  rw [show 19 / 20 * radius n + radius n * (1/20) = radius n by ring, radius, exp_log hl]
  exact hlo

end
end Asymptotics.GenBetaRidge
end
