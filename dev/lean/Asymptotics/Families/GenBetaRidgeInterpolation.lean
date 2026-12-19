module

public import Asymptotics.Families.GenBetaRidgeLattice
public import Asymptotics.Families.GenBetaRidgeOmitted
public import Asymptotics.Families.GenBetaRidgeOscillation
import all Asymptotics.Families.GenBetaRidgeMesh

set_option linter.style.header false

/-! # Interpolation on the retained blocks

Apply the fourth-moment modulus estimate on the regular lattice of each
block. The combined cell count keeps the total error probability vanishing
at the same tolerance as a single mesh spanning the scan.

## Deviations

The conclusion concerns only the retained blocks. It imposes no condition
on the process between successive blocks.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
open Face

private theorem retained_count (n : ℕ) (u : ℝ) :
    meshCount u (u + blockLength n) (meshWidth n) = points n := by
  rw [meshCount, meshIndex, add_sub_cancel_left, meshWidth, one_div, div_inv_eq_mul, points]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem retained_interpolation (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, ∀ k, ∀ t ∈ Icc (origin i.1 k) (origin i.1 k + blockLength i.1),
      ∃ j, |scan (fun l : Fin i.1 ↦ s.obs l i.2) (exp t) -
        scan (fun l : Fin i.1 ↦ s.obs l i.2) (exp (lattice i.1 j + origin i.1 k))| ≤
        1 / radius i.1 := by
  obtain ⟨K, hk, ht⟩ := scan_mesh_tail s
  apply highProbability_iff.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (mesh_zero K)
    (Eventually.of_forall fun _ ↦ bot_le)
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [lattice_spec, window_cover, radius_atTop.eventually (eventually_gt_atTop 0),
    hlog.eventually (eventually_ge_atTop 1), eventually_gt_atTop (0 : ℕ)] with n hs hw hr hl hn
  change 1 ≤ log n at hl
  have hp := zero_lt_one.trans_le hl
  have hq : 1 ≤ sqrt (log n) := le_sqrt_of_sq_le (by simpa using hl)
  have hh : 0 < meshWidth n := div_pos one_pos (zero_lt_one.trans_le hq)
  have hh' : meshWidth n ≤ 1 := (div_le_one (zero_lt_one.trans_le hq)).mpr hq
  let X (w : Ω) (t : ℝ) := scan (fun l : Fin n ↦ s.obs l w) (exp t)
  let E (k : Fin (blockCount n)) := {w | ∃ t ∈ Icc (origin n k) (origin n k + blockLength n),
    1 / radius n < |X w t -
      X w (meshPoint (origin n k) (meshWidth n) (meshIndex (origin n k) (meshWidth n) t))|}
  have he (k) : P (E k) ≤
      ENNReal.ofReal (points n * (K * meshWidth n ^ 4 / (1 / radius n) ^ 4)) := by
    have huv : origin n k ≤ origin n k + blockLength n :=
      le_add_of_nonneg_right (sq_nonneg _)
    have hv : origin n k + blockLength n ≤ log n - 10 * radius n :=
      (hw.1 k (right_mem_Icc.mpr huv)).2
    rw [← retained_count n (origin n k)]
    exact ht n _ _ _ _ huv ((le_log_iff_exp_le (Nat.cast_pos.mpr hn)).mp
      (hv.trans (sub_le_self _ (by positivity)))) hh hh' (by positivity)
  refine (measure_mono (t := ⋃ k, E k) ?_).trans ((measure_iUnion_fintype_le P E).trans
    ((Finset.sum_le_sum (fun k _ ↦ he k)).trans ?_))
  · intro w h
    change ¬∀ k, ∀ t ∈ Icc (origin n k) (origin n k + blockLength n),
      ∃ j, |X w t - X w (lattice n j + origin n k)| ≤ 1 / radius n at h
    push Not at h
    obtain ⟨k, t, ht', hbad⟩ := h
    refine mem_iUnion.mpr ⟨k, t, ht', ?_⟩
    have hi := (meshIndex_spec hh ht').1
    rw [retained_count] at hi
    simpa only [meshPoint, lattice, meshWidth, mul_one_div, add_comm] using hbad ⟨_, hi⟩
  rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    ← ENNReal.ofReal_natCast, ← ENNReal.ofReal_mul (by positivity), ← mul_assoc]
  apply ENNReal.ofReal_le_ofReal
  have hc := hs.2.2
  simp only [Fintype.card_prod, Fintype.card_bool, Fintype.card_fin, Nat.cast_mul,
    Nat.cast_ofNat] at hc
  have hsize : (blockCount n : ℝ) * points n ≤ 2 * log n * sqrt (log n) := by linarith
  refine (mul_le_mul_of_nonneg_right hsize (by positivity)).trans ?_
  unfold meshWidth
  have hq' := zero_lt_one.trans_le hq
  apply le_of_eq
  field_simp
  ring_nf
  rw [sq_sqrt hp.le]

#print axioms retained_interpolation

end Asymptotics.GenBetaRidge
end
