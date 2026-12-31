module

public import Asymptotics.Families.FKMLUniformPole
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounds for the spatial score of a uniform FKML endpoint

## Deviations
These local bounds require both shapes in the upper half of the square.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Pole

def upper := Icc (1 / 2 : ℝ) 1

variable {a b p : ℝ}

theorem half_pos (ha : a ∈ upper) : 0 < a := by linarith [ha.1]

theorem power (ha : a ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1) : p ≤ p ^ a := by
  simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2 ha.2

theorem unit (ha : a ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1) : 1 ≤ p ^ (a - 1) := by
  rw [rpow_sub_one hp.1.ne', le_div_iff₀ hp.1, one_mul]
  exact power ha hp

private theorem tail_bounds (hb : b ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1) :
    p ≤ tail b (1 - p) ∧ tail b (1 - p) ≤ p / b := by
  have h := half_pos hb
  have h1 := rpow_one_add_le_one_add_mul_self
    (s := -p) (by linarith [hp.2]) h.le hb.2
  rw [← sub_eq_add_neg] at h1
  rw [tail, ite_eq_right h.ne']
  refine ⟨(le_div_iff₀ h).mpr (by linarith), div_le_div_of_nonneg_right ?_ h.le⟩
  rcases hp.2.eq_or_lt with he|he
  · rw [he, sub_self, zero_rpow h.ne']; linarith
  linarith [power hb (show 1 - p ∈ Ioc (0 : ℝ) 1 from ⟨sub_pos.mpr he, by linarith [hp.1]⟩)]

theorem gap_bounds (ha : a ∈ upper) (hb : b ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1) :
    p ^ a ≤ gap a b p ∧ gap a b p ≤ 4 * p ^ a := by
  have hn := hp.1
  have h := half_pos ha
  have h' := half_pos hb
  obtain ⟨hl, hr⟩ := tail_bounds hb hp
  have h1 : p ^ a ≤ p ^ a / a := (le_div_iff₀ h).mpr
    (mul_le_of_le_one_right (by positivity) ha.2)
  have h2 : p ^ a / a ≤ 2 * p ^ a := (div_le_iff₀ h).mpr (by
    nlinarith [mul_le_mul_of_nonneg_left ha.1 (rpow_pos_of_pos hn a).le])
  have h3 : p / b ≤ 2 * p := (div_le_iff₀ h').mpr (by nlinarith [hb.1])
  unfold gap
  constructor <;> linarith [power ha hp]

def coeff (a b p : ℝ) :=
  gap b a (1 - p) * (gap a b p / p / jac a b p) * (p ^ (a - 1) / jac a b p)

def opp (a b p : ℝ) :=
  (gap b a (1 - p) / (1 - p) / jac a b p) * ((1 - p) ^ (b - 1) / jac a b p)

theorem split_pole (a b p : ℝ) (hg : gap a b p ≠ 0) :
    pole a b p = (1 - a) * coeff a b p / gap a b p - (1 - b) * opp a b p := by
  unfold pole slope coeff opp
  simp only [div_eq_mul_inv]
  field_simp [hg]

theorem ratio (ha : a ∈ upper) (hb : b ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1) :
    0 ≤ p ^ (a - 1) / jac a b p ∧ p ^ (a - 1) / jac a b p ≤ 1 ∧
    p ^ (a - 1) / jac a b p ≤ gap a b p / p / jac a b p ∧
    gap a b p / p / jac a b p ≤ 4 := by
  obtain ⟨h1, h2⟩ := gap_bounds ha hb hp
  have h := hp.1
  have hu := sub_nonneg.mpr hp.2
  have hd : 0 < jac a b p := by unfold jac; positivity
  refine ⟨by positivity, (div_le_one hd).mpr ?_, div_le_div_of_nonneg_right ?_ hd.le,
    (div_le_iff₀ hd).mpr ?_⟩
  · exact le_add_of_nonneg_right (by positivity)
  · rw [rpow_sub_one h.ne']
    exact div_le_div_of_nonneg_right h1 h.le
  unfold jac
  rw [rpow_sub_one h.ne']
  have ht := div_le_div_of_nonneg_right h2 h.le
  rw [mul_div_assoc] at ht
  linarith [rpow_nonneg hu (b - 1)]

private theorem flip_gap (p : ℝ) : gap a b (1 - (1 - p)) = gap a b p := by
  rw [sub_sub_cancel]

private theorem flip_jac (p : ℝ) : jac b a (1 - p) = jac a b p := by
  simp [jac, add_comm]

theorem coefficients (ha : a ∈ upper) (hb : b ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1) :
    coeff a b p ∈ Icc (0 : ℝ) 16 ∧ opp a b p ∈ Icc (0 : ℝ) 4 := by
  rcases hp.2.eq_or_lt with rfl|ht
  · norm_num [coeff, opp, gap, tail, zero_rpow (half_pos hb).ne', (half_pos ha).ne']
  have hh : 1 - p ∈ Ioc (0 : ℝ) 1 := ⟨sub_pos.mpr ht, by linarith [hp.1]⟩
  obtain ⟨hu, hv, hw, hz⟩ := ratio ha hb hp
  have h := ratio hb ha hh
  rw [flip_jac] at h
  obtain ⟨hl, hr⟩ := gap_bounds hb ha hh
  have h1 := (rpow_pos_of_pos hh.1 b).le.trans hl
  have h2 := hr.trans (mul_le_of_le_one_right (by norm_num)
    (rpow_le_one hh.1.le hh.2 (half_pos hb).le))
  have h3 := hu.trans hw
  have h4 := h.1.trans h.2.2.1
  unfold coeff opp
  refine ⟨⟨by positivity, ?_⟩, ⟨mul_nonneg h4 h.1, ?_⟩⟩
  · exact (mul_le_of_le_one_right (by positivity) hv).trans
      (by linarith [  mul_le_mul h2 hz h3 (by norm_num) ])
  exact (mul_le_of_le_one_right h4 h.2.1).trans h.2.2.2

theorem near_coeff (ha : a ∈ upper) (hb : b ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1)
    (ht : p ≤ 1 / 2) : 1 / 18 ≤ coeff a b p := by
  have hh : 1 - p ∈ Ioc (0 : ℝ) 1 := ⟨by linarith, by linarith [hp.1]⟩
  have h1 := (power hb hh).trans (gap_bounds hb ha hh).1
  have h2 : (1 - p) ^ (b - 1) ≤ 2 := by
    rw [rpow_sub_one hh.1.ne', div_le_iff₀ hh.1]
    linarith [rpow_le_one hh.1.le hh.2 (half_pos hb).le]
  have h3 : 1 / 3 ≤ p ^ (a - 1) / jac a b p := by
    have := hp.1
    have := hh.1
    rw [le_div_iff₀ (show 0 < jac a b p by unfold jac; positivity)]
    unfold jac
    linarith [unit ha hp]
  have h4 := h3.trans (ratio ha hb hp).2.2.1
  have h5 := mul_le_mul (show 1 / 2 ≤ gap b a (1 - p) by linarith) h4
    (by norm_num) (by linarith)
  exact (by norm_num : (1 : ℝ) / 18 ≤ 1 / 2 * (1 / 3) * (1 / 3)).trans
    (mul_le_mul h5 h3 (by norm_num) (by linarith))

private theorem log_bound (ha : a ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1)
    {n : ℝ} (hn : 0 < n) (hl : 1 - a ≤ 144 * n * p ^ a) :
    0 ≤ log p * (a - 1) ∧
    log p * (a - 1) ≤ 2 * ((1 - a) * log 144 + (1 - a) * log n - (1 - a) * log (1 - a)) := by
  have h := log_nonpos hp.1.le hp.2
  have h0 := mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr ha.2) h
  constructor
  · linarith
  rcases ha.2.eq_or_lt with h1|h1
  · simp [h1]
  have h2 := hp.1
  have he := log_le_log (sub_pos.mpr h1) hl
  rw [log_mul (by positivity) (by positivity), log_mul (by positivity) hn.ne', log_rpow h2] at he
  have he' := mul_le_mul_of_nonneg_left he (sub_nonneg.mpr ha.2)
  linarith [mul_le_mul_of_nonpos_right ha.1 h0]

variable {A B T N : ℕ → ℝ}

theorem coeff_limit (hN : Tendsto N atTop atTop)
    (ha : Tendsto A atTop (𝓝 1)) (hb : Tendsto B atTop (𝓝 1)) (ht : Tendsto T atTop (𝓝 0))
    {v : ℝ} (hv : Tendsto (fun i ↦ √(N i) * (1 - A i)) atTop (𝓝 v))
    (h : ∀ᶠ i in atTop, A i ∈ upper ∧ B i ∈ upper ∧ T i ∈ Ioc (0 : ℝ) 1 ∧
      1 - A i ≤ 144 * N i * (T i) ^ (A i)) :
    Tendsto (fun i ↦ coeff (A i) (B i) (T i)) atTop (𝓝 1) := by
  have hn := hN.eventually (eventually_gt_atTop (0 : ℝ))
  have hlog : Tendsto (fun i ↦ log (N i) / √(N i)) atTop (𝓝 0) := by
    simp_rw [sqrt_eq_rpow]
    exact ((isLittleO_log_rpow_atTop (by norm_num : (0 : ℝ)<1 / 2)).tendsto_div_nhds_zero).comp hN
  have hm : Tendsto (fun i ↦ (1 - A i) * log (N i)) atTop (𝓝 0) := by
    have hh := hv.mul hlog
    rw [mul_zero] at hh
    refine hh.congr' ?_
    filter_upwards [hn] with i hi
    field_simp
  have hc : Tendsto (fun i ↦ 1 - A i) atTop (𝓝 0) := by simpa using ha.const_sub 1
  have hcl : Tendsto (fun i ↦ (1 - A i) * log (1 - A i)) atTop (𝓝 0) := by
    simpa using! (Real.continuous_mul_log.tendsto 0).comp hc
  have hw : Tendsto (fun i ↦ log (T i) * (A i - 1)) atTop (𝓝 0) := by
    have hh := (((hc.mul_const (log 144)).add hm).sub hcl).const_mul 2
    simp only [zero_mul, zero_add, sub_self, mul_zero] at hh
    have hg := (h.and hn).mono fun i hi ↦
      log_bound hi.1.1 hi.1.2.2.1 hi.2 hi.1.2.2.2
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
      (hg.mono fun i hi ↦ hi.1) (hg.mono fun i hi ↦ hi.2)
  have hl : Tendsto (fun i ↦ (T i) ^ (A i - 1)) atTop (𝓝 1) := by
    have hh := (Real.continuous_exp.tendsto 0).comp hw
    rw [exp_zero] at hh
    exact hh.congr' (h.mono fun i hi ↦ (rpow_def_of_pos hi.2.2.1.1 _).symm)
  have hr : Tendsto (fun i ↦ (1 - T i) ^ (B i - 1)) atTop (𝓝 1) := by
    simpa using ((ht.const_sub 1).rpow (hb.sub_const 1) (Or.inl (by norm_num)))
  have hd : Tendsto (fun i ↦ jac (A i) (B i) (T i)) atTop (𝓝 2) := by
    simpa [jac, one_add_one_eq_two] using hl.add hr
  have hf : Tendsto (fun i ↦ gap (B i) (A i) (1 - T i)) atTop (𝓝 2) := by
    have ht' := (ht.const_sub 1).rpow hb (Or.inl (by norm_num))
    have hm' := ht.rpow ha (Or.inr (by norm_num))
    have hh := (ht'.div hb one_ne_zero).add ((hm'.const_sub 1).div ha one_ne_zero)
    norm_num at hh
    refine hh.congr' ?_
    filter_upwards [h] with i hi
    simp [gap, tail, (half_pos hi.1).ne']
  have hg : Tendsto (fun i ↦ tail (B i) (1 - T i) / T i) atTop (𝓝 1) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun i ↦ 1 / B i) atTop (𝓝 1) by
        simpa only [one_div_one] using!
          (tendsto_const_nhds (x := (1 : ℝ))).div hb one_ne_zero) ?_ ?_
    · filter_upwards [h] with i hi
      exact (one_le_div hi.2.2.1.1).mpr (tail_bounds hi.2.1 hi.2.2.1).1
    filter_upwards [h] with i hi
    rw [div_le_iff₀ hi.2.2.1.1, one_div, inv_mul_eq_div]
    exact (tail_bounds hi.2.1 hi.2.2.1).2
  have he : Tendsto (fun i ↦ gap (A i) (B i) (T i) / T i) atTop (𝓝 2) := by
    have hh := (hl.div ha one_ne_zero).add hg
    norm_num at hh
    refine hh.congr' ?_
    filter_upwards [h] with i hi
    rw [gap, add_div, rpow_sub_one hi.2.2.1.1.ne', div_right_comm]
  have hh := (hf.mul (he.div hd (by norm_num))).mul (hl.div hd (by norm_num))
  norm_num at hh
  exact hh

def force (a b p : ℝ) := (1 - a) * coeff a b p / gap a b p

theorem gap_pos (ha : a ∈ upper) (hb : b ∈ upper) (hp : p ∈ Ioc (0 : ℝ) 1) :
    0 < gap a b p := (rpow_pos_of_pos hp.1 a).trans_le (gap_bounds ha hb hp).1

theorem force_limit (hN : Tendsto N atTop atTop)
    (ha : Tendsto A atTop (𝓝 1)) (hb : Tendsto B atTop (𝓝 1))
    {v : ℝ} (hv : Tendsto (fun i ↦ √(N i) * (1 - A i)) atTop (𝓝 v))
    (h : ∀ᶠ i in atTop, A i ∈ upper ∧ B i ∈ upper ∧ T i ∈ Ioc (0 : ℝ) 1)
    (hf : Tendsto (fun i ↦ force (A i) (B i) (T i) / N i) atTop (𝓝 1)) :
    Tendsto (fun i ↦ √(N i) * N i * gap (A i) (B i) (T i)) atTop (𝓝 v) := by
  have hn := hN.eventually (eventually_gt_atTop (0 : ℝ))
  have hf' := hf.eventually (lt_mem_nhds zero_lt_one)
  have hsmall : Tendsto T atTop (𝓝 0) := by
    have hm := (ha.const_sub 1).mul_const 16
    have hh := (hm.div_atTop hN).div hf one_ne_zero
    rw [zero_div] at hh
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
      (h.mono fun i hi ↦ hi.2.2.1.le) ?_
    filter_upwards [h, hn, hf'] with i hi hn' hp
    obtain ⟨h1, h2, h3⟩ := hi
    have h4 := gap_pos h1 h2 h3
    refine ((power h1 h3).trans (gap_bounds h1 h2 h3).1).trans ?_
    rw [Pi.div_apply, le_div_iff₀ hp, ← mul_div_assoc, div_le_div_iff_of_pos_right hn', force,
      mul_div_cancel₀ _ h4.ne']
    exact mul_le_mul_of_nonneg_left (coefficients h1 h2 h3).1.2 (sub_nonneg.mpr h1.2)
  have hk := coeff_limit hN ha hb hsmall hv (by
    filter_upwards [h, hn, hsmall.eventually (gt_mem_nhds (by norm_num : (0 : ℝ)<1 / 2)),
      hf.eventually (gt_mem_nhds (by norm_num : (1 : ℝ)<2))] with i hi hn' ht hforce
    obtain ⟨h1, h2, h3⟩ := hi
    refine ⟨h1, h2, h3, ?_⟩
    rw [div_lt_iff₀ hn', force, div_lt_iff₀ (gap_pos h1 h2 h3)] at hforce
    have he := mul_le_mul_of_nonneg_left (near_coeff h1 h2 h3 ht.le) (sub_nonneg.mpr h1.2)
    linarith [mul_le_mul_of_nonneg_left (gap_bounds h1 h2 h3).2 hn'.le])
  have he := (hv.mul hk).div hf one_ne_zero
  rw [mul_one, div_one] at he
  refine he.congr' ?_
  filter_upwards [h, hn, hf'] with i hi hn' hp
  rw [Pi.div_apply, div_eq_iff hp.ne', ← mul_div_assoc, force]
  have hg := gap_pos hi.1 hi.2.1 hi.2.2
  field_simp

end Asymptotics.FKMLGlobal.Uniform.Cone.Pole
