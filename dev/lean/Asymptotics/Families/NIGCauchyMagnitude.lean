module

public import Asymptotics.Families.NIGCauchyDraw
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Bounds
import Mathlib.Tactic

set_option linter.style.header false

/-! # Ordered Cauchy magnitudes on an exponential path

Each fixed rank has a reciprocal-arrival limit. The same reciprocal
arrivals dominate all ranks in all sufficiently large rows.

## Deviations

The bound depends on the exponential path. We work on the full-probability
set of positive paths with the growth conditions in `LeftEMGEdgeUnique.good`.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.NIGCauchy
open LeftEMGEdgeUnique (good)
open BhattDepth (arrival arrival_pos depth depth_limit depth_pos depth_lt)

variable {x : ℕ → ℝ} {n i : ℕ}

private theorem mag_eq (hn : 0 < n) (x : ℕ → ℝ) (i : ℕ) :
    mag n i x = (tan (π * depth n i x / n))⁻¹ := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [mag, ← tan_pi_div_two_sub]
  congr 1
  unfold depth
  field_simp
  ring

theorem magnitude_limit (hx : x ∈ good) (i : ℕ) :
    Tendsto (fun n : ℕ ↦ mag n i x / n) atTop (𝓝 (points x i)) := by
  have ha := arrival_pos hx i
  have hd := (depth_limit hx i).const_mul π
  let u (n : ℕ) := π * depth n i x / n
  have hu : Tendsto u atTop (𝓝[≠] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨hd.div_atTop tendsto_natCast_atTop_atTop,?_⟩
    filter_upwards [eventually_gt_atTop i] with n hn
    have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
    exact (show 0 < u n by unfold u; positivity [depth_pos hx hn]).ne'
  have h := ((tendsto_tan_div_nhdsNE_zero.comp hu).mul hd).inv₀ (by positivity)
  rw [points,abs_of_pos (by positivity),one_div]
  rw [one_mul] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop i] with n hn
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have hd' := depth_pos hx hn
  simp only [Function.comp_apply,u,mag_eq (show 0 < n by omega)]
  rw [div_div_eq_mul_div,div_mul_cancel₀ _ (by positivity),mul_inv_rev]
  ring

private theorem mag_bound (hx : x ∈ good) (hi : i < n) :
    |mag n i x / n| ≤ 1 / (π * depth n i x) := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have hd := depth_pos hx hi
  have hu : 0 < π * depth n i x / n := by positivity
  have hl : π * depth n i x / n < π / 2 := by
    rw [div_lt_iff₀ hn]
    linarith only [mul_lt_mul_of_pos_left (depth_lt (x:=x) hi) pi_pos]
  have h := lt_tan hu hl
  have ht := hu.trans h
  rw [mag_eq (by omega),abs_of_pos (by positivity),← one_div,div_div]
  exact one_div_le_one_div_of_le (by positivity) ((div_lt_iff₀ hn).mp h).le

theorem magnitude_bound (hx : x ∈ good) :
    ∃ C > 0, ∀ᶠ n : ℕ in atTop, ∀ i < n, |mag n i x / n| ≤ C * points x i := by
  obtain ⟨A,hA,ha⟩ := BhattDepth.arrival_upper hx
  obtain ⟨D,hD,hd,_⟩ := BhattDepth.lower hx
  have hp := half_pos (arrival_pos hx 0)
  let C := 6 + (A + 6*D) / (arrival x 0 / 2)
  refine ⟨C,by unfold C; positivity,?_⟩
  filter_upwards [(depth_limit hx 0).eventually (lt_mem_nhds (half_lt_self (arrival_pos hx 0)))]
    with n hn i hi
  have hb : arrival x 0 / 2 ≤ depth n i x :=
    le_trans (le_of_lt hn) (BhattDepth.depth_mono hx (Nat.zero_le i) hi)
  have h1 := mul_le_mul_of_nonneg_left hb
    (show 0 ≤ (A + 6*D) / (arrival x 0 / 2) by positivity)
  rw [div_mul_cancel₀ _ hp.ne'] at h1
  have h2 : arrival x i ≤ C * depth n i x := by
    unfold C
    rw [add_mul]
    linarith only [ha i, hd n i hi, h1, Nat.cast_nonneg (α:=ℝ) i]
  apply (mag_bound hx hi).trans
  have h3 := arrival_pos hx i
  have h4 := depth_pos hx hi
  rw [points,abs_of_pos (by positivity)]
  field_simp
  simpa only [mul_comm] using h2

end Asymptotics.NIGCauchy
