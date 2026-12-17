module

public import Asymptotics.Families.NIGCauchyFit
public import Asymptotics.Families.NIGCauchyRegular
public import Asymptotics.Families.NIGCauchyContrast
public import Asymptotics.Families.NIGCauchyReport
import Mathlib.Tactic

set_option linter.style.header false

/-! # Feasible trials at the Cauchy apex

The regular location and scale displacement is divided by the square
root of the sample size. Both cone coordinates are divided by the
sample size. Every fixed admissible pair then gives feasible trials for
all sufficiently large samples.

## Deviations

The regular constraints form a linear subspace in the standardized
coordinates. The cone may also be restricted to its apex.
-/

@[expose] public section
open Set Real Filter Topology
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGCauchy

noncomputable def trial (v : V) (a : ℝ × ℝ) (n : ℕ) : Param :=
  let u := center + (√(n : ℝ))⁻¹ • v
  (a.1 / n, a.2 / n, u 1, u 0)

theorem base_trial (v : V) (a : ℝ × ℝ) (n : ℕ) :
    base (trial v a n) = center + (√(n : ℝ))⁻¹ • v := by
  ext i
  fin_cases i <;> rfl

theorem trial_limit (v : V) (a : ℝ × ℝ) : Tendsto (trial v a) atTop (𝓝 truth) := by
  have hn := tendsto_natCast_atTop_atTop (R := ℝ)
  have hs := (Real.tendsto_sqrt_atTop.comp hn).inv_tendsto_atTop
  have hv : Tendsto (fun n : ℕ ↦ center + (√(n : ℝ))⁻¹ • v) atTop (𝓝 center) := by
    simpa using (hs.smul_const v).const_add center
  have hi (i : Fin 2) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).continuousAt.tendsto.comp hv
  exact (hn.const_div_atTop a.1).prodMk_nhds ((hn.const_div_atTop a.2).prodMk_nhds
    ((hi 1).prodMk_nhds (hi 0)))

variable {U : Submodule ℝ V} {held apex : Bool} {v : V} {a : ℝ × ℝ} {n : ℕ}

theorem trial_mem (hv : v ∈ U) (ha : a ∈ cone held) (he : apex = true → a = 0) :
    ∀ᶠ n in atTop, trial v a n ∈ feasibleSet U held apex := by
  have hd : Tendsto (fun n ↦ (trial v a n).2.2.1) atTop (𝓝 1) :=
    (show Continuous (fun q : Param ↦ q.2.2.1) by fun_prop).continuousAt.tendsto.comp
      (trial_limit v a)
  filter_upwards [hd.eventually (lt_mem_nhds zero_lt_one)] with n hn
  refine ⟨hn, ?_, ?_, ?_, ?_⟩
  · change |a.2 / (n : ℝ)| ≤ a.1 / (n : ℝ)
    rw [abs_div, Nat.abs_cast]
    exact div_le_div_of_nonneg_right ha.1 (Nat.cast_nonneg _)
  · rw [base_trial, add_sub_cancel_left]
    exact U.smul_mem _ hv
  · intro h
    simp [trial, ha.2 h]
  · intro h
    simp [trial, he h]

theorem trial_regular (v : V) (a : ℝ × ℝ) (hn : 0 < n) :
    regular n (trial v a n) = v := by
  have hs : 0 < √(n : ℝ) := by positivity
  rw [regular, base_trial, add_sub_cancel_left, smul_smul, mul_inv_cancel₀ hs.ne', one_smul]

theorem trial_scaled (v : V) (a : ℝ × ℝ) (hn : 0 < n) :
    scaled n (trial v a n) = a := by
  have hs : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  simp [scaled, trial, mul_div_cancel₀ _ hs.ne']

theorem scaled_mem (n : ℕ) {q : Param} (hq : q ∈ feasibleSet U held apex) :
    scaled n q ∈ cone held := by
  refine ⟨?_, fun h ↦ ?_⟩
  · simp only [scaled, abs_mul, Nat.abs_cast]
    exact mul_le_mul_of_nonneg_left hq.2.1 (Nat.cast_nonneg _)
  · simp [scaled, hq.2.2.2.1 h]

theorem scaled_zero (n : ℕ) {q : Param} (hq : q ∈ feasibleSet U held true) :
    scaled n q = 0 := by
  have ha := hq.2.2.2.2 rfl
  have hb := abs_nonpos_iff.mp (hq.2.1.trans_eq ha)
  simp [scaled, ha, hb]

noncomputable def best (U : Submodule ℝ V) (z : V) :=
  Face.argmax U.isClosed_of_finiteDimensional U.zero_mem curvature z

theorem best_continuous (U : Submodule ℝ V) : Continuous (best U) :=
  (Face.argmax_lipschitz U.isClosed_of_finiteDimensional U.convex U.zero_mem curvature).continuous

theorem best_mem (U : Submodule ℝ V) (z : V) : best U z ∈ U :=
  (Face.argmax_spec U.isClosed_of_finiteDimensional U.zero_mem curvature z).1

theorem best_min (U : Submodule ℝ V) (z : V) :
    IsMinOn (Face.criterion J z) (U : Set V) (best U z) :=
  (Face.argmax_spec U.isClosed_of_finiteDimensional U.zero_mem curvature z).2

end Asymptotics.NIGCauchy
