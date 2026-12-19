module

public import Asymptotics.Families.GenBetaRidgeMesh

set_option linter.style.header false

/-! # From pointwise exponential tails to the uniform scan bound

There are at most twice the square of log n mesh points for all large n.
A pointwise tail of twice the inverse cube of log n thus suffices.
The interpolation error fits in the remaining sixth of the radius.

## Deviations

The probability bound at each deterministic point is a hypothesis.
No independence across powers is required.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenBetaRidge

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- A pointwise bound at deterministic points controls the projection
of every index onto the left endpoint of its cell. -/
theorem mesh_pointwise {u v h : ℝ} (huv : u ≤ v) (hh : 0 < h)
    (E : ℝ → Set Ω) {p : ℝ} (he : ∀ t ∈ Icc u v, P (E t) ≤ ENNReal.ofReal p) :
    P {w | ∃ t ∈ Icc u v, w ∈ E (meshPoint u h (meshIndex u h t))} ≤
      ENNReal.ofReal (meshCount u v h * p) := by
  let N := meshCount u v h
  have hb (i : ℕ) (hi : i ∈ Finset.range N) :
      P (E (meshPoint u h i)) ≤ ENNReal.ofReal p :=
    he _ (meshPoint_mem huv hh (Finset.mem_range.mp hi))
  refine (measure_mono (t := ⋃ i ∈ Finset.range N, E (meshPoint u h i)) ?_).trans
    ((measure_biUnion_finset_le _ _).trans ((Finset.sum_le_sum hb).trans ?_))
  · rintro w ⟨t, ht, hw⟩
    exact mem_iUnion₂.mpr ⟨_, Finset.mem_range.mpr (meshIndex_spec hh ht).1, hw⟩
  rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← ENNReal.ofReal_natCast,
    ← ENNReal.ofReal_mul (by positivity)]

private theorem mesh_cost {n : ℕ} {u v : ℝ}
    (hl : 1 ≤ log n) (hu : 0 ≤ u) (huv : u ≤ v) (hv : v ≤ log n) :
    (meshCount u v (meshWidth n) : ℝ) * (2 * exp (-(3 * radius n))) ≤
      4 / log n := by
  have hp := zero_lt_one.trans_le hl
  have hs : sqrt (log n) ≤ log n := (sqrt_le_iff.mpr ⟨hp.le, by nlinarith⟩)
  have hcount := (meshCount_log hl hu huv hv).trans
    (mul_le_mul_of_nonneg_left hs (by positivity))
  refine (mul_le_mul_of_nonneg_right hcount
    (by positivity : 0 ≤ 2 * exp (-(3 * radius n)))).trans ?_
  rw [exp_neg, show (3:ℝ) = ↑(3:ℕ) by norm_num, exp_nat_mul, radius, exp_log hp]
  apply le_of_eq
  field_simp
  ring

variable [IsProbabilityMeasure P]

theorem mesh_upper (s : IIDSample P (expMeasure 1))
    (hs : ∀ᶠ n : ℕ in atTop, ∀ t ∈ window n,
      P {w | radius n / 3 < |scan (fun i : Fin n ↦ s.obs i w) (exp t)|} ≤
        ENNReal.ofReal (2 * exp (-(3 * radius n)))) :
    ∀ᶠ i in highProbability P, ∀ a ∈ powers i.1,
      |scan (fun j : Fin i.1 ↦ s.obs j i.2) a| ≤ radius i.1 / 2 := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have hzero : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (4 / log n)) atTop (𝓝 0) := by
    simpa [Function.comp_def, div_eq_mul_inv] using
      ENNReal.tendsto_ofReal (hlog.inv_tendsto_atTop.const_mul 4)
  have hgrid : ∀ᶠ i in highProbability P, ∀ t ∈ window i.1,
      |scan (fun j : Fin i.1 ↦ s.obs j i.2)
        (exp (meshPoint (10 * radius i.1) (meshWidth i.1)
          (meshIndex (10 * radius i.1) (meshWidth i.1) t)))| ≤ radius i.1 / 3 := by
    apply highProbability_iff.mpr
    refine tendsto_order.2 ⟨fun _ hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le, ?_⟩
    intro η hη
    filter_upwards [hs, central_window info_pos, hlog.eventually (eventually_ge_atTop 1),
      hzero.eventually (Iio_mem_nhds hη)] with n h hn hl he
    change 1 ≤ log n at hl
    have huv : 10 * radius n ≤ log n - 10 * radius n := nonempty_Icc.mp hn.1
    have hh : 0 < meshWidth n := div_pos one_pos (sqrt_pos_of_pos (zero_lt_one.trans_le hl))
    have hcost := mesh_cost hl (by linarith [hn.2.1]) huv (by linarith [hn.2.1])
    let E := fun t ↦ {w | radius n / 3 < |scan (fun j : Fin n ↦ s.obs j w) (exp t)|}
    refine (measure_mono ?_).trans_lt ((mesh_pointwise huv hh E h).trans_lt
      ((ENNReal.ofReal_le_ofReal hcost).trans_lt he))
    intro w hw
    change ¬∀ t ∈ window n, |scan (fun j : Fin n ↦ s.obs j w)
      (exp (meshPoint (10 * radius n) (meshWidth n)
        (meshIndex (10 * radius n) (meshWidth n) t)))| ≤ radius n / 3 at hw
    push Not at hw
    exact hw
  filter_upwards [hgrid, scan_mesh_window s,
    highProbability_atTop P (radius_atTop.eventually (eventually_ge_atTop 6))]
    with i hg hm hr
  rintro _ ⟨t, ht, rfl⟩
  have hrem : 1 / radius i.1 ≤ 1 := (div_le_one (by linarith)).mpr (by linarith)
  have hdiff := (abs_sub_abs_le_abs_sub _ _).trans (hm t ht)
  linarith only [hdiff, hg t ht, hrem, hr]

end Asymptotics.GenBetaRidge
end
