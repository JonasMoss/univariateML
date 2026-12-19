module

public import Asymptotics.Families.GenBetaRidgeBulkSplit
public import Asymptotics.Families.GenBetaRidgeRace

set_option linter.style.header false

/-! # Joint limit of the retained scan groups and the bulk score

The two signed groups have limiting intensity shares r/2 and 1-r/2.
The separate bulk threshold contributes a standard normal CDF factor.

## Deviations

The retained grid is deterministic. Winner locations require an
additional comparison on the original continuous window.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem pad_zero : Tendsto padding atTop (𝓝 0) :=
  ((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp radius_atTop).const_div_atTop 1

theorem contest_limit (s : IIDSample P (expMeasure 1)) {r : ℝ}
    (hr : r ∈ Icc (0 : ℝ) 1) (e : Bool) (x y z : ℝ) :
    Tendsto (fun n ↦ P.real (contest s r e x y z n))
      atTop (𝓝 (raceCDF (r / 2) x y * normalCDF z)) := by
  obtain ⟨err, he, h⟩ := bulk_split s 4
  have hb : ∀ᶠ n in atTop,
      let μ := copies Bool (lattice n) (blockCount n)
      let b := fun j : RaceIndex n ↦ level (if tag r e n j then x else y) n
      μ.real {w | ∀ j, signs j.1 * w j ≤ b j - 2 * padding n} *
        normalCDF (z - padding n) - err n ≤ P.real (contest s r e x y z n) ∧
      P.real (contest s r e x y z n) ≤ μ.real {w | ∀ j, signs j.1 * w j ≤ b j + 2 * padding n} *
        normalCDF (z + padding n) + err n := by
    filter_upwards [h, layout, lattice_spec] with n hn hl ht
    obtain ⟨hv, hs⟩ := hl (lattice n) ht.1
    exact hn (lattice n) (origin n) ht.2.2
      (fun i j ↦ (hv i j).resolve_left (exp_ne_zero _)) hs signs signs_abs
      (fun j ↦ level (if tag r e n j then x else y) n) z
  have hF : ContinuousAt (fun t ↦ raceCDF (r / 2) (x + t) (y + t) * normalCDF z) 0 := by
    unfold raceCDF
    fun_prop
  have hF' := hF.tendsto
  simp only [add_zero] at hF'
  rw [tendsto_order]
  constructor
  · intro a ha
    obtain ⟨t, ht, hat⟩ := ((eventually_mem_nhdsWithin (s := Iio (0 : ℝ))).and
      ((hF'.mono_left nhdsWithin_le_nhds).eventually (lt_mem_nhds ha))).exists
    have hz := normalCDF_continuous.continuousAt.tendsto.comp (pad_zero.const_sub z)
    rw [sub_zero] at hz
    have hl := ((race_limit hr e (x + t) (y + t)).mul hz).sub he
    rw [sub_zero] at hl
    filter_upwards [hb, level_gap (add_lt_of_neg_right (a := x) ht),
      level_gap (add_lt_of_neg_right (a := y) ht),
      hl.eventually (lt_mem_nhds hat)] with n hn hx hy hlt
    refine hlt.trans_le (le_trans ?_ hn.1)
    refine sub_le_sub (mul_le_mul_of_nonneg_right (measureReal_mono ?_)
      (show 0 ≤ normalCDF _ from measureReal_nonneg)) le_rfl
    intro w hw j
    exact (hw j).trans (le_sub_iff_add_le.mpr (by dsimp only; split <;> assumption))
  · intro a ha
    obtain ⟨t, ht, hat⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))).and
      ((hF'.mono_left nhdsWithin_le_nhds).eventually (gt_mem_nhds ha))).exists
    have hz := normalCDF_continuous.continuousAt.tendsto.comp (pad_zero.const_add z)
    rw [add_zero] at hz
    have hl := ((race_limit hr e (x + t) (y + t)).mul hz).add he
    rw [add_zero] at hl
    filter_upwards [hb, level_gap (lt_add_of_pos_right x ht), level_gap (lt_add_of_pos_right y ht),
      hl.eventually (gt_mem_nhds hat)] with n hn hx hy hlt
    refine hn.2.trans_lt (lt_of_le_of_lt ?_ hlt)
    refine add_le_add (mul_le_mul_of_nonneg_right (measureReal_mono ?_)
      (show 0 ≤ normalCDF _ from measureReal_nonneg)) le_rfl
    intro w hw j
    exact (hw j).trans (by dsimp only; split <;> assumption)

theorem total_limit (s : IIDSample P (expMeasure 1)) (x z : ℝ) :
    Tendsto (fun n ↦ P.real (total s x z n)) atTop (𝓝 (gumbelCDF x * normalCDF z)) := by
  simpa only [contest_diag, race_diag] using
    contest_limit s (r := 0) ⟨le_rfl, zero_le_one⟩ true x x z

end
end Asymptotics.GenBetaRidge
end
