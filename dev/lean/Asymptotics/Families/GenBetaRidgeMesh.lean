module

public import Asymptotics.Families.GenBetaRidgeOscillation
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Discretizing the generalized beta scan

The left endpoint of each cell is fixed independently of the data.
A union bound over cells transfers the fourth moment estimate to the
whole interval. At spacing 1 / √(log n), the error is at most 1 / log log n
with probability tending to one.

## Deviations

The high probability result concerns deterministic intervals contained
in [0, log n]. The last cell is truncated at the right endpoint, and may
consist of that endpoint alone.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenBetaRidge
noncomputable section

def meshIndex (u h t : ℝ) := ⌊(t-u)/h⌋₊

def meshCount (u v h : ℝ) := meshIndex u h v + 1

def meshPoint (u h : ℝ) (i : ℕ) := u + i*h

def meshWidth (n : ℕ) := 1 / sqrt (log n)

variable {u v h : ℝ}

theorem meshCount_le (huv : u ≤ v) (hh : 0 < h) :
    (meshCount u v h : ℝ) ≤ (v-u)/h + 1 := by
  simp only [meshCount, meshIndex, Nat.cast_add, Nat.cast_one]
  exact add_le_add (Nat.floor_le (div_nonneg (sub_nonneg.mpr huv) hh.le)) le_rfl

theorem meshPoint_mem (huv : u ≤ v) (hh : 0 < h) {i : ℕ} (hi : i < meshCount u v h) :
    meshPoint u h i ∈ Icc u v := by
  have h' : (i : ℝ) ≤ (v-u)/h := (Nat.cast_le.mpr (Nat.le_of_lt_succ hi)).trans
    (Nat.floor_le (div_nonneg (sub_nonneg.mpr huv) hh.le))
  exact ⟨le_add_of_nonneg_right (by positivity),
    by unfold meshPoint; linarith [(le_div_iff₀ hh).mp h']⟩

theorem meshIndex_spec (hh : 0 < h) {t : ℝ} (ht : t ∈ Icc u v) :
    meshIndex u h t < meshCount u v h ∧
      meshPoint u h (meshIndex u h t) ≤ t ∧ t < meshPoint u h (meshIndex u h t) + h := by
  refine ⟨Nat.lt_succ_of_le (Nat.floor_mono
    (div_le_div_of_nonneg_right (sub_le_sub ht.2 le_rfl) hh.le)), ?_, ?_⟩
  · unfold meshPoint meshIndex
    linarith only [(le_div_iff₀ hh).mp (Nat.floor_le (div_nonneg (sub_nonneg.mpr ht.1) hh.le))]
  unfold meshPoint meshIndex
  linarith only [(div_lt_iff₀ hh).mp (Nat.lt_floor_add_one ((t-u)/h))]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- A fourth moment bound on each cell suffices, without independence
or a measurability assumption on the supremum over a cell. -/
theorem mesh_union {K R : ℝ} (X : ℝ → Ω → ℝ) (huv : u ≤ v)
    (hh : 0 < h) (hk : 0 < K) (hr : 0 < R)
    (hosc : ∀ a b, u ≤ a → a ≤ b → b ≤ v → b ≤ a + h →
      P {w | ∃ t ∈ Icc a b, R < |X t w - X a w|} ≤ ENNReal.ofReal (K * (b - a) ^ 4 / R ^ 4)) :
    P {w | ∃ t ∈ Icc u v, R < |X t w - X (meshPoint u h (meshIndex u h t)) w|} ≤
      ENNReal.ofReal (meshCount u v h * (K * h^4 / R^4)) := by
  let E (i : ℕ) := {w | ∃ t ∈ Icc (meshPoint u h i) (min (meshPoint u h i + h) v),
    R < |X t w - X (meshPoint u h i) w|}
  have hb (i : ℕ) (hi : i ∈ Finset.range (meshCount u v h)) :
      P (E i) ≤ ENNReal.ofReal (K * h^4 / R^4) := by
    obtain ⟨ha, hb⟩ := meshPoint_mem huv hh (Finset.mem_range.mp hi)
    have hl := le_min (le_add_of_nonneg_right hh.le) hb
    refine (hosc _ _ ha hl (min_le_right _ _) (min_le_left _ _)).trans ?_
    apply ENNReal.ofReal_le_ofReal
    exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left
      (pow_le_pow_left₀ (sub_nonneg.mpr hl)
        (by linarith only [min_le_left (meshPoint u h i + h) v]) 4) hk.le) (by positivity)
  refine (measure_mono (t := ⋃ i ∈ Finset.range (meshCount u v h), E i) ?_).trans
    ((measure_biUnion_finset_le _ _).trans ((Finset.sum_le_sum hb).trans ?_))
  · rintro w ⟨t, ht, hw⟩
    obtain ⟨hi, ha, hb⟩ := meshIndex_spec hh ht
    exact mem_iUnion₂.mpr ⟨_, Finset.mem_range.mpr hi, t, ⟨ha, le_min hb.le ht.2⟩, hw⟩
  rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← ENNReal.ofReal_natCast,
    ← ENNReal.ofReal_mul (by positivity)]

variable [IsProbabilityMeasure P]

theorem scan_mesh_tail (s : IIDSample P (expMeasure 1)) :
    ∃ K : ℝ, 0 < K ∧ ∀ (n : ℕ) (u v h R : ℝ), u ≤ v → exp v ≤ (n:ℝ) →
      0 < h → h ≤ 1 → 0 < R →
      P {w | ∃ t ∈ Icc u v, R < |scan (fun j : Fin n ↦ s.obs j w) (exp t) -
        scan (fun j : Fin n ↦ s.obs j w) (exp (meshPoint u h (meshIndex u h t)))|} ≤
      ENNReal.ofReal (meshCount u v h * (K * h^4 / R^4)) := by
  obtain ⟨K, hk, hosc⟩ := scan_oscillation s
  refine ⟨K, hk, ?_⟩
  intro n u v h R huv hv hh hh1 hr
  refine mesh_union (fun t w ↦ scan (fun j : Fin n ↦ s.obs j w) (exp t)) huv hh hk hr ?_
  intro a b _ hab hb hlen
  exact hosc n a b R hab (by linarith) ((exp_le_exp.mpr hb).trans hv) hr

theorem meshCount_log {n : ℕ} (hl : 1 ≤ log n) (hu : 0 ≤ u) (huv : u ≤ v)
    (hv : v ≤ log n) :
    (meshCount u v (meshWidth n) : ℝ) ≤ 2 * log n * sqrt (log n) := by
  have hr : 1 ≤ sqrt (log n) := le_sqrt_of_sq_le (by simpa using hl)
  have hh : 0 < meshWidth n := div_pos one_pos (zero_lt_one.trans_le hr)
  refine (meshCount_le huv hh).trans ?_
  rw [meshWidth, one_div, div_inv_eq_mul]
  linarith only [one_le_mul_of_one_le_of_one_le hl hr, mul_le_mul_of_nonneg_right
    (show v-u ≤ log n by linarith only [hv, hu]) (sqrt_nonneg (log n))]

private theorem mesh_zero (K : ℝ) :
    Tendsto (fun n : ℕ ↦ ENNReal.ofReal (2 * K * (radius n ^ 4 / sqrt (log n))))
      atTop (𝓝 0) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have h :=
    ((isLittleO_log_rpow_rpow_atTop 4 (show (0:ℝ)<1/2 by norm_num)).tendsto_div_nhds_zero.comp
    hlog).const_mul (2 * K)
  simpa only [radius, Function.comp_def, Real.rpow_ofNat, Real.sqrt_eq_rpow,
    mul_zero, ENNReal.ofReal_zero] using ENNReal.tendsto_ofReal h

open Face

theorem scan_mesh (s : IIDSample P (expMeasure 1)) (u v : ℕ → ℝ)
    (hb : ∀ᶠ n in atTop, 0 ≤ u n ∧ u n ≤ v n ∧ v n ≤ log n) :
    ∀ᶠ i in highProbability P, ∀ t ∈ Icc (u i.1) (v i.1),
      |scan (fun j : Fin i.1 ↦ s.obs j i.2) (exp t) -
        scan (fun j : Fin i.1 ↦ s.obs j i.2)
          (exp (meshPoint (u i.1) (meshWidth i.1) (meshIndex (u i.1) (meshWidth i.1) t)))| ≤
        1 / radius i.1 := by
  obtain ⟨K, hk, ht⟩ := scan_mesh_tail s
  apply highProbability_iff.mpr
  refine tendsto_order.2 ⟨fun _ hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le, ?_⟩
  intro η hη
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [hb, (mesh_zero K).eventually (Iio_mem_nhds hη),
    radius_atTop.eventually (eventually_gt_atTop 0),
    hlog.eventually (eventually_ge_atTop 1), eventually_gt_atTop (0 : ℕ)]
    with n hn herr hr hl hN
  change 1 ≤ log n at hl
  have hp := zero_lt_one.trans_le hl
  have hs : 1 ≤ sqrt (log n) := le_sqrt_of_sq_le (by simpa using hl)
  have hh : 0 < meshWidth n := div_pos one_pos (zero_lt_one.trans_le hs)
  have hh' : meshWidth n ≤ 1 := (div_le_one (zero_lt_one.trans_le hs)).mpr hs
  have hv := (le_log_iff_exp_le (Nat.cast_pos.mpr hN)).mp hn.2.2
  refine (measure_mono ?_).trans_lt ((ht n (u n) (v n) (meshWidth n) (1 / radius n) hn.2.1 hv
    hh hh' (by positivity)).trans_lt (lt_of_le_of_lt ?_ herr))
  · intro w hw
    change ¬∀ t ∈ Icc (u n) (v n),
      |scan (fun j : Fin n ↦ s.obs j w) (exp t) -
        scan (fun j : Fin n ↦ s.obs j w)
          (exp (meshPoint (u n) (meshWidth n) (meshIndex (u n) (meshWidth n) t)))| ≤
        1 / radius n at hw
    push Not at hw
    exact hw
  apply ENNReal.ofReal_le_ofReal
  refine (mul_le_mul_of_nonneg_right (meshCount_log hl hn.1 hn.2.1 hn.2.2) (by positivity)).trans ?_
  unfold meshWidth
  have hs' := zero_lt_one.trans_le hs
  apply le_of_eq
  field_simp
  ring_nf
  rw [sq_sqrt hp.le]

theorem scan_mesh_window (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, ∀ t ∈ window i.1,
      |scan (fun j : Fin i.1 ↦ s.obs j i.2) (exp t) -
        scan (fun j : Fin i.1 ↦ s.obs j i.2)
          (exp (meshPoint (10 * radius i.1) (meshWidth i.1)
            (meshIndex (10 * radius i.1) (meshWidth i.1) t)))| ≤ 1 / radius i.1 := by
  apply scan_mesh s (fun n ↦ 10 * radius n) (fun n ↦ log n - 10 * radius n)
  filter_upwards [central_window info_pos] with n hn
  exact ⟨by linarith [hn.2.1], nonempty_Icc.mp hn.1, by linarith [hn.2.1]⟩

end
end Asymptotics.GenBetaRidge
end
