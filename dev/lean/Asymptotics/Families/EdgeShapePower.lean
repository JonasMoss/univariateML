module

public import Asymptotics.Families.EdgeShapeKernel
import Asymptotics.Families.SgedUniformFace

set_option linter.style.header false

/-! # Compactifying the power kernel by reciprocal shape

Finite powers converge to the uniform kernel inside the unit interval
and to zero outside it. Monotonicity in the residual gives joint
continuity off the edge. The value one at the edge gives upper
semicontinuity there.

## Deviations

The envelope is uniform for fitted exponents at least one. The
normalizing identity holds for every finite positive exponent.
-/

public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

theorem power_shape_peak {u : ℝ} (hu : 0 < u) :
    shapePeak powerK u⁻¹ = powerScale u := by
  have h := SgedKernel.right_kernel_integral hu one_pos
  simpa [shapePeak,powerK,powPhi,inv_ne_zero hu.ne',powerScale] using congrArg Inv.inv h

private theorem powerK_zero (t : ℝ) : powerK t 0 = 1 := by
  by_cases ht : t = 0
  · simp [powerK,ht]
  simp [powerK,ht,powPhi,zero_rpow (inv_ne_zero ht)]

private theorem powerK_nonneg (t y : ℝ) : 0 ≤ powerK t y := by
  unfold powerK
  split_ifs <;> positivity

private theorem powerK_mono {t : ℝ} (ht : 0 ≤ t) : AntitoneOn (powerK t) (Ici 0) := by
  intro y hy z _ hyz
  by_cases h : t = 0
  · by_cases hz : z ≤ 1
    · simp [powerK,h,hz,hyz.trans hz]
    simpa [powerK,h,hz] using powerK_nonneg 0 y
  simp only [powerK,ite_eq_right h,powPhi,exp_le_exp,neg_le_neg_iff]
  exact rpow_le_rpow hy hyz (inv_nonneg.mpr ht)

private theorem powerK_le_one {t y : ℝ} (ht : 0 ≤ t) (hy : 0 ≤ y) : powerK t y ≤ 1 :=
  (powerK_mono ht le_rfl hy hy).trans_eq (powerK_zero t)

private theorem powerK_fixed {y : ℝ} (hy : 0 ≤ y) (he : y ≠ 1) :
    ContinuousWithinAt (fun t ↦ powerK t y) (Ici 0) 0 := by
  have h : Tendsto (fun u : ℝ ↦ exp (-(y ^ u))) atTop (𝓝 (powerK 0 y)) := by
    rcases lt_or_gt_of_ne he with hl|hl
    · simpa [powerK,hl.le] using SgedKernel.power_inside hy hl
    simpa [powerK,not_le.mpr hl] using SgedKernel.power_outside hl
  have hc : ContinuousWithinAt (fun t ↦ powerK t y) (Ioi 0) 0 := by
    apply (h.comp tendsto_inv_nhdsGT_zero).congr'
    filter_upwards [self_mem_nhdsWithin] with t ht
    simp [powerK,powPhi,(mem_Ioi.mp ht).ne']
  exact hc.insert.mono fun x hx ↦ (mem_Ici.mp hx).eq_or_lt.imp Eq.symm id

private noncomputable abbrev region := Icc (0 : ℝ) (1 : ℝ)⁻¹ ×ˢ Ici (0 : ℝ)

private theorem powerK_cont_zero {y : ℝ} (hy : 0 ≤ y) (he : y ≠ 1) :
    ContinuousWithinAt (Function.uncurry powerK) region (0,y) := by
  have hf {r : ℝ} (hr : 0 ≤ r) (hr' : r ≠ 1) :
      Tendsto (fun z : ℝ × ℝ ↦ powerK z.1 r) (𝓝[region] (0,y)) (𝓝 (powerK 0 r)) :=
    (powerK_fixed hr hr').tendsto.comp
      (continuous_fst.continuousWithinAt.tendsto_nhdsWithin fun _ hz ↦ hz.1.1)
  have hs : Tendsto Prod.snd (𝓝[region] (0,y)) (𝓝 y) :=
    continuous_snd.continuousWithinAt
  unfold ContinuousWithinAt
  change Tendsto _ _ (𝓝 (powerK 0 y))
  rcases lt_or_gt_of_ne he with hl|hl
  · obtain ⟨r,hyr,hr⟩ := exists_between hl
    have h := hf (hy.trans hyr.le) hr.ne
    rw [show powerK 0 r = 1 by simp [powerK,hr.le]] at h
    rw [show powerK 0 y = 1 by simp [powerK,hl.le]]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' h tendsto_const_nhds ?_ ?_
    · filter_upwards [self_mem_nhdsWithin,hs.eventually (gt_mem_nhds hyr)] with z hz hzr
      exact powerK_mono hz.1.1 hz.2 (hy.trans hyr.le) (le_of_lt hzr)
    filter_upwards [self_mem_nhdsWithin] with z hz
    exact powerK_le_one hz.1.1 hz.2
  obtain ⟨r,hr,hry⟩ := exists_between hl
  have hr0 := zero_le_one.trans hr.le
  have h := hf hr0 hr.ne'
  rw [show powerK 0 r = 0 by simp [powerK,not_le.mpr hr]] at h
  rw [show powerK 0 y = 0 by simp [powerK,not_le.mpr hl]]
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun z ↦ powerK_nonneg _ _) ?_
  filter_upwards [self_mem_nhdsWithin,hs.eventually (lt_mem_nhds hry)] with z hz hzr
  exact powerK_mono hz.1.1 hr0 hz.2 (le_of_lt hzr)

private theorem powerK_cont_pos {t : ℝ} (ht : 0 < t) (y : ℝ) :
    ContinuousWithinAt (Function.uncurry powerK) region (t,y) := by
  have h : ContinuousAt (fun z : ℝ × ℝ ↦ exp (-(z.2 ^ z.1⁻¹))) (t,y) :=
    continuous_exp.continuousAt.comp
      (((continuous_snd.continuousAt (x := (t,y))).rpow
        (continuous_fst.continuousAt.inv₀ ht.ne') (Or.inr (inv_pos.mpr ht))).neg)
  apply ContinuousAt.continuousWithinAt
  apply h.congr_of_eventuallyEq
  filter_upwards [continuous_fst.continuousAt.eventually (lt_mem_nhds ht)] with z hz
  simp [Function.uncurry,powerK,powPhi,(show 0 < z.1 from hz).ne']

private theorem powerK_tail {t y : ℝ} (ht : t ∈ Icc 0 (1 : ℝ)⁻¹) (hy : 0 ≤ y) :
    powerK t y ≤ 2 / (1 + y^2 / 2) := by
  rcases le_or_gt y 1 with h|h
  · exact (powerK_le_one ht.1 hy).trans ((one_le_div (by positivity)).mpr (by nlinarith))
  by_cases hz : t = 0
  · simp only [powerK,ite_eq_left hz,ite_eq_right (not_le.mpr h)]
    positivity
  have ht' := lt_of_le_of_ne ht.1 (Ne.symm hz)
  have he : y ≤ y ^ t⁻¹ := by
    simpa using rpow_le_rpow_of_exponent_le h.le
      ((one_le_inv₀ ht').mpr (show t ≤ 1 by simpa using ht.2))
  have hh : 1 + y^2 / 2 ≤ 2 * exp y := by
    rw [show exp y = exp (y / 2) ^ 2 by rw [sq,← exp_add]; ring_nf]
    nlinarith [add_one_le_exp (y / 2)]
  rw [powerK,ite_eq_right hz,powPhi,exp_neg,← one_div]
  exact (div_le_div_iff₀ (by positivity) (by positivity)).mpr
    ((one_mul _).le.trans (hh.trans (mul_le_mul_of_nonneg_left (exp_le_exp.mpr he) two_pos.le)))

theorem power_shape_kernel : ShapeKernel powerK 1 where
  min_pos := one_pos
  zero t _ := powerK_zero t
  nonneg t _ y _ := powerK_nonneg t y
  decreasing _ ht := powerK_mono ht.1
  usc := by
    rintro ⟨t,y⟩ ⟨ht,hy⟩
    rcases (mem_Icc.mp ht).1.eq_or_lt with rfl|h
    · by_cases he : y = 1
      · subst y
        intro b hb
        have hb' : 1 < b := by simpa [Function.uncurry,powerK] using hb
        filter_upwards [self_mem_nhdsWithin] with z hz
        exact (powerK_le_one hz.1.1 hz.2).trans_lt hb'
      exact (powerK_cont_zero hy he).upperSemicontinuousWithinAt
    exact (powerK_cont_pos h y).upperSemicontinuousWithinAt
  cont := by
    intro t ht y hy he
    rcases ht.1.eq_or_lt with rfl|h
    · exact powerK_cont_zero hy he
    exact powerK_cont_pos h y
  tail := ⟨2,two_pos,fun _ ht _ hy ↦ powerK_tail ht hy⟩

end Asymptotics.ThinEdge
