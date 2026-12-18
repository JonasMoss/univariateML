module

public import Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false

/-!
# Inverting the Tukey endpoint score as shape approaches one

## Deviations

The scaled score equation at the binding observation is an input.
The conclusion requires no preliminary rate or log bound for its clearance.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

variable {r l : ℕ → ℝ} {v : ℝ}

private theorem shape_limit (hr : Tendsto r atTop atTop)
    (hv : Tendsto (fun j ↦ r j * (1 - l j)) atTop (𝓝 v)) :
    Tendsto l atTop (𝓝 1) := by
  have ht := (tendsto_const_nhds (x := (1:ℝ))).sub (hv.div_atTop hr)
  rw [sub_zero] at ht
  refine ht.congr' ?_
  filter_upwards [hr.eventually (eventually_gt_atTop 0)] with j hj
  field_simp
  ring

/-- A positive quantile test c/r³ where r is the square root of sample size.
The position and score have simultaneous limits as shape approaches one. -/
theorem probe (hr : Tendsto r atTop atTop)
    (hv : Tendsto (fun j ↦ r j * (1 - l j)) atTop (𝓝 v))
    (hl : ∀ᶠ j in atTop, l j ∈ Ioo (0 : ℝ) 1) {c : ℝ} (hc : 0 < c) :
    let u := fun j ↦ c / r j ^ 3
    Tendsto (fun j ↦ r j ^ 3 * physical (subuniformParam (l j)) (u j))
      atTop (𝓝 (2 * c)) ∧
    Tendsto (fun j ↦ subuniformObsScore (l j) (u j) / r j ^ 2)
      atTop (𝓝 (v / (4 * c))) := by
  intro u
  have hL := shape_limit hr hv
  have hrp := hr.eventually (eventually_gt_atTop (0 : ℝ))
  have hu : Tendsto u atTop (𝓝 0) := tendsto_const_nhds.div_atTop
    ((tendsto_pow_atTop (by decide : 3 ≠ 0)).comp hr)
  have hi : ∀ᶠ j in atTop, u j ∈ Ioo (0 : ℝ) 1 := by
    filter_upwards [hrp, hu.eventually (gt_mem_nhds one_pos)] with j hj hj'
    exact ⟨div_pos hc (by positivity), hj'⟩
  have ht : Tendsto (fun j ↦ u j ^ (l j - 1)) atTop (𝓝 1) := by
    have hh := (((tendsto_const_nhds (x := log c)).div_atTop hr).sub
      ((Real.isLittleO_log_id_atTop.tendsto_div_nhds_zero.comp hr).const_mul 3)).mul hv.neg
    simp only [mul_zero, sub_zero, zero_mul] at hh
    have he := Real.continuous_exp.continuousAt.tendsto.comp hh
    rw [exp_zero] at he
    refine he.congr' ?_
    filter_upwards [hi, hrp] with j hj hj'
    rw [Function.comp_apply, rpow_def_of_pos hj.1, show log (u j) = log c - 3 * log (r j) by
      unfold u; rw [log_div hc.ne' (pow_ne_zero _ hj'.ne'), log_pow]; norm_num]
    dsimp only [Function.comp_apply, id_eq]
    congr 1
    field_simp
    ring
  constructor
  · have hs : Tendsto (fun j ↦ (1 - (1 - u j) ^ l j) / u j) atTop (𝓝 1) := by
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hL tendsto_const_nhds ?_ ?_
      · filter_upwards [hi, hl] with j hj hj'
        have h := rpow_one_add_le_one_add_mul_self (show -1 ≤ -u j by linarith [hj.2])
          hj'.1.le hj'.2.le
        rw [← sub_eq_add_neg] at h
        exact (le_div_iff₀ hj.1).mpr (by linarith)
      · filter_upwards [hi, hl] with j hj hj'
        have h := rpow_le_rpow_of_exponent_ge (sub_pos.mpr hj.2)
          (show 1 - u j ≤ 1 by linarith [hj.1]) hj'.2.le
        rw [rpow_one] at h
        exact (div_le_iff₀ hj.1).mpr (by linarith)
    have ht' := (ht.add hs).mul_const c
    rw [one_add_one_eq_two] at ht'
    refine ht'.congr' ?_
    filter_upwards [hi, hl, hrp] with j hj hj' h
    rw [subuniform_physical_formula hj'.1, rpow_sub_one hj.1.ne']
    have he : r j ^ 3 * u j = c := by unfold u; field_simp
    field_simp [hj.1.ne']
    linear_combination -(u j ^ l j + 1 - (1 - u j)^l j) * he
  · have hw := (tendsto_const_nhds (x := (1:ℝ))).sub hu
    rw [sub_zero] at hw
    have h₁ := hw.rpow (hL.sub_const 1) (Or.inl one_ne_zero)
    have h₂ := hw.rpow (hL.sub_const 2) (Or.inl one_ne_zero)
    simp only [one_rpow] at h₁ h₂
    have hD := (hL.mul ((ht.add h₁).pow 2)).mul_const c
    have hN := hv.mul (ht.sub (hu.mul h₂))
    have hh := hN.div hD (by positivity)
    norm_num at hh
    refine hh.congr' ?_
    filter_upwards [hi, hl, hrp] with j hj hj' h
    simp only [Pi.div_apply]
    rw [subuniformObsScore, show l j - 2 = l j - 1 - 1 by ring,
      rpow_sub_one (y := l j - 1) hj.1.ne', show l j - 1 - 1 = l j - 2 by ring]
    have he : c = r j ^ 3 * u j := by unfold u; field_simp
    rw [he]
    have ha := rpow_pos_of_pos hj.1 (l j - 1)
    have hb := rpow_pos_of_pos (sub_pos.mpr hj.2) (l j - 1)
    field_simp [hj.1.ne', hj'.1.ne']
    ring


def slope (a : ℝ) := deriv (fun y ↦ log (density y (subuniformParam a)))

private theorem strict (a : ℝ) (ha : a ∈ Ioo (0 : ℝ) 1) :
    StrictAntiOn (slope a) (Ioo 0 2) := by
  intro x hx y hy hxy
  unfold slope
  rw [← subuniformPhysicalScore_eq ha.1 ha.2 hx, ← subuniformPhysicalScore_eq ha.1 ha.2 hy]
  exact subuniformPhysicalScore_strictAnti ha.1 ha.2 hx hy hxy

/-- Recover the clearance in fitted halfwidth units from the binding
score divided by n. The group size k is one for separate endpoints and
two when the location constraint ties the endpoint shifts together. -/
theorem invert (hr : Tendsto r atTop atTop)
    (hv : Tendsto (fun j ↦ r j * (1 - l j)) atTop (𝓝 v)) (hv' : 0 < v)
    (hl : ∀ᶠ j in atTop, l j ∈ Ioo (0 : ℝ) 1) {k : ℝ} (hk : 0 < k)
    {y : ℕ → ℝ} (hy : ∀ᶠ j in atTop, y j ∈ Ioo (0 : ℝ) 2)
    (he : Tendsto (fun j ↦ slope (l j) (y j) / r j ^ 2) atTop (𝓝 (k / 2))) :
    Tendsto (fun j ↦ r j ^ 3 * y j) atTop (𝓝 (v / k)) := by
  let x (c : ℝ) (j : ℕ) := physical (subuniformParam (l j)) (c / r j ^ 3)
  have hp := hr.eventually (eventually_gt_atTop (0 : ℝ))
  have hu (c : ℝ) (hc : 0 < c) : ∀ᶠ j in atTop, c / r j ^ 3 ∈ Ioo (0 : ℝ) 1 := by
    have ht : Tendsto (fun j ↦ c / r j ^ 3) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop ((tendsto_pow_atTop (by decide : 3 ≠ 0)).comp hr)
    filter_upwards [hp, ht.eventually (gt_mem_nhds one_pos)] with j hj hj'
    exact ⟨by positivity, hj'⟩
  have hx (c : ℝ) (hc : 0 < c) : ∀ᶠ j in atTop, x c j ∈ Ioo (0 : ℝ) 2 := by
    filter_upwards [hl, hu c hc] with j hj hj'
    rw [← subuniformParam_image hj.1]
    exact mem_image_of_mem _ hj'
  have hs (c : ℝ) (hc : 0 < c) :
      Tendsto (fun j ↦ slope (l j) (x c j) / r j ^ 2) atTop (𝓝 (v / (4 * c))) := by
    refine (probe hr hv hl hc).2.congr' ?_
    filter_upwards [hl, hu c hc] with j hj hj'
    unfold slope x
    rw [(subuniformObsScore_deriv hj.1 hj.2 hj').deriv]
  apply tendsto_order.mpr
  constructor
  · intro a ha
    obtain ⟨b, hb, hb'⟩ := exists_between (max_lt ha (div_pos hv' hk))
    let c := b/2
    have hc : 0 < c := half_pos ((le_max_right _ _).trans_lt hb)
    have hac : a < 2*c := by unfold c; linarith [(le_max_left _ _).trans_lt hb]
    have hkc : k/2 < v/(4*c) := by
      rw [lt_div_iff₀ (by positivity)]
      unfold c
      linarith [(lt_div_iff₀ hk).mp hb']
    filter_upwards [hp, hl, hy, hx c hc, Tendsto.eventually_lt
      he (hs c hc) hkc, (probe hr hv hl hc).1.eventually (lt_mem_nhds hac)]
      with j hj lj yj xj hsj hj'
    have hxy := (strict _ lj).lt_iff_gt yj xj |>.mp
      ((div_lt_div_iff_of_pos_right (by positivity : 0 < r j ^ 2)).mp hsj)
    exact hj'.trans (mul_lt_mul_of_pos_left hxy (by positivity))
  · intro a ha
    obtain ⟨b, hb, hb'⟩ := exists_between ha
    let c := b/2
    have hc : 0 < c := half_pos ((div_pos hv' hk).trans hb)
    have hac : 2*c < a := by unfold c; linarith
    have hkc : v/(4*c) < k/2 := by
      rw [div_lt_iff₀ (by positivity)]
      unfold c
      linarith [(div_lt_iff₀ hk).mp hb]
    filter_upwards [hp, hl, hy, hx c hc, Tendsto.eventually_lt
      (hs c hc) he hkc, (probe hr hv hl hc).1.eventually (gt_mem_nhds hac)]
      with j hj lj yj xj hsj hj'
    have hxy := (strict _ lj).lt_iff_gt xj yj |>.mp
      ((div_lt_div_iff_of_pos_right (by positivity : 0 < r j ^ 2)).mp hsj)
    exact (mul_lt_mul_of_pos_left hxy (by positivity : 0 < r j ^ 3)).trans hj'

end Asymptotics.TukeyLambdaRegular.Alias
end
end
