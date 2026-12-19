module

public import Asymptotics.Families.GenBetaRidgeRetained

set_option linter.style.header false

/-! # Distinct levels for the two ridge signs

On one block, a joint exceedance of different signed levels entails a
joint exceedance at the lower level. Its negligible probability leaves
the sum of the two one-sided intensities in the exponent.

## Deviations

The product limit concerns independent copies of the Gaussian lattice
block. The signed levels are fixed on the Gumbel scale.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

def pairSafe (n : ℕ) (e : Bool) (x y : ℝ) :=
  {w : Fin (points n) → ℝ | ∀ b j, signs b * w j ≤ level (if b = e then x else y) n}

theorem pairSafe_measurable (n : ℕ) (e : Bool) (x y : ℝ) :
    MeasurableSet (pairSafe n e x y) := by
  simp_rw [pairSafe, Set.ofPred_forall]
  exact MeasurableSet.iInter fun b ↦ MeasurableSet.iInter fun j ↦
    measurableSet_le (by fun_prop) measurable_const

private theorem lattice_dense (x : ℝ) :
    ∀ᶠ n in atTop, ∀ y ∈ Icc 0 (blockLength n), ∃ j,
      |y - lattice n j| ≤ 1 / (level x n) ^ 2 := by
  filter_upwards [lattice_spec, mesh_level x] with n hn hmesh y hy
  obtain ⟨j, hj⟩ := hn.2.1 y hy
  exact ⟨j, hj.trans hmesh⟩

private theorem mixed_opposite (e : Bool) (x y : ℝ) :
    Tendsto (fun n : ℕ ↦ log n / blockLength n * (blockLaw (lattice n)).real
      (hit id (signs e) (level x n) ∩ hit id (signs (!e)) (level y n))) atTop (𝓝 0) := by
  have h := block_opposite lattice (min x y) (lattice_spec.mono fun _ hn ↦ hn.1)
    (lattice_dense _)
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have hp : ∀ᶠ n : ℕ in atTop, 0 ≤ log n / blockLength n := by
    filter_upwards [hlog.eventually (eventually_ge_atTop 0),
      blockLength_top.eventually (eventually_ge_atTop 0)] with n hn hb
    exact div_nonneg hn hb
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (hp.mono fun n hn ↦ mul_nonneg hn measureReal_nonneg) ?_
  filter_upwards [hp] with n hn
  refine mul_le_mul_of_nonneg_left (measureReal_mono ?_) hn
  rintro w ⟨⟨i, hi⟩, ⟨j, hj⟩⟩
  have hm : Monotone (fun z ↦ level z n) := fun _ _ hz ↦
    sqrt_le_sqrt (mul_le_mul_of_nonneg_left (add_le_add_right hz _) (by norm_num))
  have hx := lt_of_le_of_lt (hm (min_le_left x y)) hi
  have hy := lt_of_le_of_lt (hm (min_le_right x y)) hj
  cases e
  · exact ⟨⟨j, hy⟩, ⟨i, hx⟩⟩
  · exact ⟨⟨i, hx⟩, ⟨j, hy⟩⟩

private theorem pair_intensity (e : Bool) (x y : ℝ) :
    Tendsto (fun n : ℕ ↦ log n / blockLength n *
      (blockLaw (lattice n)).real (pairSafe n e x y)ᶜ) atTop
      (𝓝 ((exp (-x) + exp (-y)) / 2)) := by
  have hone (b : Bool) (z : ℝ) :
      Tendsto (fun n : ℕ ↦ log n / blockLength n * (blockLaw (lattice n)).real
        (hit id (signs b) (level z n))) atTop (𝓝 (1 / 2 * exp (-z))) := by
    simpa [blockProb, exceed, hit] using block_intensity lattice z
      (lattice_spec.mono fun _ hn ↦ hn.1) (lattice_dense z) (fun _ : Unit ↦ signs b)
      (fun _ ↦ signs_abs b) (Function.injective_of_subsingleton _)
  have h := ((hone e x).add (hone (!e) y)).sub (mixed_opposite e x y)
  rw [show 1 / 2 * exp (-x) + 1 / 2 * exp (-y) - 0 = (exp (-x) + exp (-y)) / 2 by ring] at h
  refine h.congr' (Eventually.of_forall fun n ↦ ?_)
  have hu : (pairSafe n e x y)ᶜ =
      hit id (signs e) (level x n) ∪ hit id (signs (!e)) (level y n) := by
    ext w
    simp only [pairSafe, hit, mem_union, mem_compl_iff, mem_ofPred_eq, not_forall, not_le, id_eq]
    cases e <;> simp [Bool.exists_bool, or_comm]
  have he := measureReal_union_add_inter (μ := blockLaw (lattice n))
    (s := hit id (signs e) (level x n)) (hit_measurable id (signs (!e)) (level y n))
  dsimp only
  rw [hu, ← mul_add, ← he, mul_add, add_sub_cancel_right]

theorem pair_limit (e : Bool) (x y : ℝ) {m : ℕ → ℕ} {a : ℝ}
    (ha : Tendsto (fun n ↦ (m n : ℝ) * (blockLength n / log n)) atTop (𝓝 a)) :
    Tendsto (fun n ↦ ((blockLaw (lattice n)).real (pairSafe n e x y)) ^ m n) atTop
      (𝓝 (exp (-(a * ((exp (-x) + exp (-y)) / 2))))) := by
  have hl := pair_intensity e x y
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have he : ∀ᶠ n : ℕ in atTop, blockLength n / log n * (log n / blockLength n) = 1 := by
    filter_upwards [hlog.eventually (eventually_gt_atTop 0),
      blockLength_top.eventually (eventually_gt_atTop 0)] with n hn hb
    change 0 < log n at hn
    field_simp
  have hp := block_ratio.mul hl
  rw [zero_mul] at hp
  refine (BlockPacking.rare_power
    (p := fun n ↦ (blockLaw (lattice n)).real (pairSafe n e x y)ᶜ)
    (m := m) (hp.congr' ?_) ((ha.mul hl).congr' ?_)).congr' ?_
  · filter_upwards [he] with n hn
    rw [← mul_assoc, hn, one_mul]
  · filter_upwards [he] with n hn
    rw [mul_assoc, ← mul_assoc (blockLength n / log n), hn, one_mul]
  exact Eventually.of_forall fun n ↦ by
    dsimp only
    rw [measureReal_compl (pairSafe_measurable n e x y), probReal_univ, sub_sub_cancel]

end
end Asymptotics.GenBetaRidge
end
