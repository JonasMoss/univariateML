module

public import Asymptotics.Families.FKMLShiftBound
public import Asymptotics.Families.FKMLShiftStationary
public import Asymptotics.Families.FKMLShiftTrial
import Mathlib.Tactic

set_option linter.style.header false

/-!
# From a uniform FKML criterion bound to the estimator comparison

## Deviations
Issue #114. The uniform bound is an explicit input. Consistency brings
the joint fit into the local neighborhood. Only the reference fit and
the projected Gaussian trial need bounded scaled coordinates.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

private theorem rates {t R K ε δ : ℝ} (ht : 1 / 2 < t)
    (hK : 0 < K) (hε : 0 < ε) (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ b Y : ℝ, |(n : ℝ) ^ t * -(t * b)| ≤ R → |Y| ≤ R →
      |(n : ℝ) ^ t * b| ≤ 2 * R ∧ |b| ≤ δ ∧ |Y / √(n : ℝ)| ≤ δ ∧
      K * n * b ^ 2 ≤ ε / 2 := by
  have ht0 : 0 < t := by linarith
  have hB : Tendsto (fun n : ℕ ↦ 2 * R / (n : ℝ) ^ t) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop ((tendsto_rpow_atTop ht0).comp tendsto_natCast_atTop_atTop)
  have hY : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hr : Tendsto (fun n : ℕ ↦ 2 * R / (n : ℝ) ^ (t - 1 / 2)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop
      ((tendsto_rpow_atTop (sub_pos.mpr ht)).comp tendsto_natCast_atTop_atTop)
  have hlim : Tendsto (fun n : ℕ ↦ K * (2 * R / (n : ℝ) ^ (t - 1 / 2)) ^ 2)
      atTop (𝓝 0) := by simpa using (hr.pow 2).const_mul K
  filter_upwards [hB.eventually (ge_mem_nhds hδ), hY.eventually (ge_mem_nhds hδ),
    hlim.eventually (ge_mem_nhds (half_pos hε)), eventually_gt_atTop 0]
    with n hbn hyn hn hn' b Y hb hy
  have hn0 : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  have hp := rpow_pos_of_pos hn0 t
  have hs := sqrt_pos.mpr hn0
  have hbr : |(n : ℝ) ^ t * b| ≤ 2 * R := by
    rw [mul_neg, abs_neg, mul_left_comm, abs_mul, abs_of_pos ht0] at hb
    linarith only [hb, mul_le_mul_of_nonneg_right ht.le (abs_nonneg ((n : ℝ) ^ t * b))]
  refine ⟨hbr, ?_, ?_, ?_⟩
  · apply le_trans _ hbn
    rwa [le_div_iff₀' hp, ← abs_of_pos hp, ← abs_mul]
  · rw [abs_div, abs_of_pos hs]
    exact (div_le_div_of_nonneg_right hy hs.le).trans hyn
  have hle : √(n : ℝ) * |b| ≤ 2 * R / (n : ℝ) ^ (t - 1 / 2) := by
    rw [rpow_sub hn0, ← sqrt_eq_rpow, div_div_eq_mul_div, le_div_iff₀ hp]
    rw [abs_mul, abs_of_pos hp] at hbr
    linarith only [mul_le_mul_of_nonneg_left hbr hs.le]
  have hsq := pow_le_pow_left₀ (by positivity) hle 2
  rw [mul_pow, sq_sqrt hn0.le, sq_abs] at hsq
  rw [mul_assoc]
  exact (mul_le_mul_of_nonneg_left hsq hK.le).trans hn

private theorem charge_cost {η ε K R x b Y : ℝ} {n : ℕ}
    (hn : 0 < n) (hη : 0 < η) (h₁ : η ≤ ε) (h₂ : η * R ^ 2 ≤ ε / 2)
    (hb : K * n * b ^ 2 ≤ ε / 2) (hY : |Y| ≤ R) :
    η * (n * (x ^ 2 + (Y / √(n : ℝ)) ^ 2)) + K * n * b ^ 2 ≤
      ε * (1 + (√(n : ℝ) * x) ^ 2) := by
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hy := pow_le_pow_left₀ (abs_nonneg Y) hY 2
  rw [sq_abs] at hy
  rw [mul_add (n : ℝ), div_pow, mul_pow, sq_sqrt hn0.le, mul_div_cancel₀ _ hn0.ne']
  linarith only [mul_le_mul_of_nonneg_left hy hη.le, h₂, hb,
    mul_le_mul_of_nonneg_right h₁ (show 0 ≤ (n : ℝ) * x ^ 2 by positivity)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {a b : Option ℝ} {Q B : ℕ → Ω → Chart}

theorem compare_ls (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hf : GlobalFit s hq (some q.1.2) a b Q)
    (hfB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B)
    (h : BoundLS (fromSide s d) (orient d q)) :
    CompareLS s d q Q B := by
  obtain ⟨c, hc, hbound⟩ := h
  refine ⟨c, hc, ?_⟩
  intro R hR ε hε
  let η := min ε (ε / 2 / R ^ 2)
  have hη : 0 < η := by unfold η; positivity
  have h₁ : η ≤ ε := min_le_left _ _
  have h₂ : η * R ^ 2 ≤ ε / 2 :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  obtain ⟨δ, hδ, K, hK, hcost⟩ := hbound (2 * R) (by positivity) η hη
  have hk : q ∈ holds none (some q.1.2) a b := by
    cases d <;> simp [side, orient] at hd hr' <;> simp [hd, hr', holds, allowed]
  let z := orient d q
  filter_upwards [hf, ref_stationary s d hq ht hr hfB, Strong.held_mle hq (observed s hq),
    hcost, trial_data s d hq ht hr hd hr' hf hfB hR]
    with w hfit hbase hstrong hcw hw
  have hconv := (hstrong _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
  have hm : Tendsto (fun n ↦ |locStep z (orient d (Q n w))|) atTop (𝓝 0) := by
    have h₀ : Continuous (fun v : Chart ↦ (orient d v).1.1) := by
      cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    simpa [locStep, z, Function.comp_def] using
      (((h₀.tendsto q).comp hconv).sub_const (orient d q).1.1).div_const (orient d q).1.2 |>.abs
  have hx : Tendsto (fun n ↦ |(orient d (Q n w)).2.2 - z.2.2|) atTop (𝓝 0) := by
    have h₀ : Continuous (fun v : Chart ↦ (orient d v).2.2) := by
      cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    simpa [z, Function.comp_def] using
      (((h₀.tendsto q).comp hconv).sub_const (orient d q).2.2).abs
  filter_upwards [hbase, hcw, hw, hm.eventually (ge_mem_nhds hδ),
    hx.eventually (ge_mem_nhds hδ), rates (R := R) ht.1 hK hε hδ, eventually_gt_atTop 0]
    with n hb hn hn' hm' hx' hrate hn0 hB hY
  have hg := hn' hB hY
  unfold scaledShift at hB
  rw [hb.1] at hB
  obtain ⟨hbr, hbδ, hyδ, hbk⟩ := hrate _ _ hB hY
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn0 : (0 : ℝ) < n)
  have heq := mul_div_cancel₀ (targetLS s d q n w) hs.ne'
  have hfit' := hn _ _ _ _ hm' hbδ hx' hyδ hbr (by rw [heq]; linarith only [hR, hY]) hg
  rw [heq] at hfit'
  exact hfit'.trans (charge_cost hn0 hη h₁ h₂ hbk hY)

end Asymptotics.FKMLMixed
