module

public import Asymptotics.Families.FKMLCriticalGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical and fractional FKML trials at held location

## Deviations
Issues #142 and #164. Use the location chart even at fixed location. A scale
or shape correction recovers the specified endpoint exactly.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {q z : Chart} {f : Free} {b : ℝ} {v : V}

theorem held_trial_closed (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1/2 : ℝ) 1)
    (hl : f.loc = false) (hv : v ∈ cone q.2.1 q.2.2 f)
    (hs : q.2.2 + v 2 ∈ Icc (-1:ℝ) 1) (hn : ‖v‖ ≤ 1/4) (hb : |b| ≤ 1/4)
    (hn' : ‖v‖ ≤ 1 - q.2.1) (hb' : 2 * |b| ≤ 1 - q.2.1)
    (hf : f.scale = false → f.fast = false → b = 0) :
    ∃ y : V, multiChart false q b y ∈ domain ∩ multiHolds f q ∧
      ‖y-v‖ ≤ 2*|b| + 16*‖v‖^2 := by
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hb0 : 0 < 1+b := by linarith [(abs_le.mp hb).1]
  have he := hv.1 hl
  have hx := (PiLp.norm_apply_le v 1).trans hn
  have h1 : 0 < q.2.1 + v 1 := by linarith [(abs_le.mp hx).1, ht.1]
  have ha : 0 < 1 + v 1 / q.2.1 := by
    rw [add_comm, ← neg_lt_iff_pos_add, lt_div_iff₀ ht0]
    linarith
  by_cases h : f.scale = false
  · have h0 := hv.2.1 h
    have hv1 : v 1 = 0 := by rw [← he, h0, mul_zero]
    let a := -q.2.1 * b / (1+b)
    have hab : |a| ≤ 2 * |b| := by
      unfold a
      rw [abs_div, abs_mul, abs_neg, abs_of_pos ht0, abs_of_pos hb0, div_le_iff₀ hb0]
      rw [mul_right_comm 2, mul_comm 2]
      exact mul_le_mul_of_nonneg_right (by linarith [ht.2, (abs_le.mp hb).1]) (abs_nonneg b)
    let y := v + (EuclideanSpace.single 1 a : V)
    have hy0 : y 0 = 0 := by simp [y, h0]
    have hy1 : y 1 = a := by simp [y,hv1]
    have hy2 : y 2 = v 2 := by simp [y]
    have hy : 0 < q.2.1 + y 1 := by
      rw [hy1, show q.2.1 + a = q.2.1 / (1+b) by unfold a; field_simp; ring]
      positivity
    refine ⟨y, ?_, ?_⟩
    · rw [multiChart, multiStep_move false ht0 hb0 hy, mem_inter_iff, multiHolds_iff]
      simp only [Bool.false_eq_true, ↓reduceIte, hy0,hy1,hy2,exp_zero,mul_one]
      have hr : 1 / (q.2.1 + a) = (1+b) / q.2.1 := by
        rw [hy1] at hy
        field_simp
        unfold a
        field_simp
        ring
      refine ⟨⟨hq.1, ?_, hs⟩, by simp [hr], fun _ ↦ trivial, ?_, ?_⟩
      · rw [hy1] at hy
        constructor <;> linarith [(abs_le.mp hab).2]
      · intro g; simp [a,hf h g]
      · intro g; simp [hv.2.2.2.1 g]
    unfold y
    rw [add_sub_cancel_left]
    simpa using (show |a| ≤ 2*|b| + 16*‖v‖^2 by linarith [abs_nonneg b, sq_nonneg ‖v‖])
  let l := log (1+b) + log (1 + v 1 / q.2.1)
  let y := v + (EuclideanSpace.single 0 (l-v 0) : V)
  have hy0 : y 0 = l := by simp [y]
  have hy1 : y 1 = v 1 := by simp [y]
  have hy2 : y 2 = v 2 := by simp [y]
  refine ⟨y, ?_, ?_⟩
  · rw [multiChart, multiStep_move false ht0 hb0 (by rw [hy1]; exact h1),
      mem_inter_iff, multiHolds_iff]
    simp only [Bool.false_eq_true, ↓reduceIte, hy0,hy1,hy2]
    have hr : exp l / (q.2.1 + v 1) = (1+b) / q.2.1 := by
      unfold l
      rw [exp_add, exp_log hb0, exp_log ha]
      field_simp
    refine ⟨⟨mul_pos hq.1 (exp_pos _), ?_, hs⟩, by simp [hr], fun g ↦ (h g).elim, ?_, ?_⟩
    · constructor <;> linarith [(abs_le.mp ((PiLp.norm_apply_le v 1).trans hn')).2]
    · intro g; simp [hv.2.2.1 g]
    · intro g; simp [hv.2.2.2.1 g]
  have hlog := pivotB_bound_closed true ht hx
  simp only [pivotB, ↓reduceIte] at hlog
  have hsq := sq_le_sq.mpr ((PiLp.norm_apply_le v 1).trans (le_abs_self _))
  have hh : |l-v 0| ≤ 2*|b| + 16*‖v‖^2 := by
    unfold l
    rw [add_sub_assoc, show v 0 = v 1 / q.2.1 from (eq_div_iff ht0.ne').mpr ((mul_comm _ _).trans he)]
    exact (abs_add_le _ _).trans (add_le_add (stretch_log_bound (by linarith : |b| ≤ 1/2))
      (hlog.trans (by linarith)))
  simpa [y] using hh

theorem held_distance_closed (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1/2 : ℝ) 1)
    (hl : f.loc = false) (hz : z ∈ domain ∩ multiHolds f q)
    (hn : ‖multiCoord false q z‖ ≤ 1/4) (hm : |shift q z| ≤ 1/4) :
    ∃ u ∈ cone q.2.1 q.2.2 f, ‖multiCoord false q z - u‖ ≤
      2*|shift q z| + 16*‖multiCoord false q z‖^2 := by
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  let x := multiCoord false q z
  let m := shift q z
  obtain ⟨hL,hS,hA,hB⟩ := multiHolds_iff.mp hz.2
  have hs (h : f.scale = false) : x 0 = 0 := by simp [x,multiCoord,hS h,hq.1.ne']
  have hf (h : f.fast = false) : x 1 = 0 := by simp [x,multiCoord,hA h]
  have hb (h : f.slow = false) : x 2 = 0 := by simp [x,multiCoord,hB h]
  have hr (h : q.2.2 = -1) : 0 ≤ x 2 := by
    simpa [x,multiCoord,h] using sub_nonneg.mpr hz.1.2.2.1
  have hx : |x 1| ≤ 1/4 := (PiLp.norm_apply_le x 1).trans hn
  have ha : 0 < z.2.1 := by
    change |z.2.1 - q.2.1| ≤ 1/4 at hx
    linarith [(abs_le.mp hx).1, ht.1]
  have he : x 0 = log (1+m) + log (1+x 1/q.2.1) := by
    have h1 : 0 < 1+m := by unfold m; linarith [(abs_le.mp hm).1]
    have h2 : 0 < 1+x 1/q.2.1 := by
      rw [add_comm, ← neg_lt_iff_pos_add, lt_div_iff₀ ht0]
      linarith [(abs_le.mp hx).1, ht.1]
    rw [← log_mul h1.ne' h2.ne']
    change log (z.1.2 / q.1.2) = log ((1+shift q z)*(1+(z.2.1-q.2.1)/q.2.1))
    congr 1
    rw [shift, lower, lower, unit, hL hl]
    have hp := hq.1
    field_simp
    ring
  have hlog := pivotB_bound_closed true ht hx
  simp only [pivotB, ↓reduceIte] at hlog
  have hsq := sq_le_sq.mpr ((PiLp.norm_apply_le x 1).trans (le_abs_self _))
  have hd : |x 0 - x 1/q.2.1| ≤ 2*|m| + 16*‖x‖^2 := by
    rw [he,add_sub_assoc]
    exact (abs_add_le _ _).trans (add_le_add (stretch_log_bound (hm.trans (by norm_num)))
      (hlog.trans (by linarith)))
  by_cases h : f.scale = false
  · let u := x - (EuclideanSpace.single 1 (x 1) : V)
    refine ⟨u, ?_, ?_⟩
    · refine ⟨?_,?_,?_,?_,?_⟩ <;> simp [u,hs h] <;> assumption
    have hh : |x 1| ≤ 2*|m| + 16*‖x‖^2 := by
      rw [hs h, zero_sub, abs_neg, abs_div, abs_of_pos ht0] at hd
      exact (show |x 1| ≤ |x 1| / q.2.1 from
        (le_div_iff₀ ht0).mpr (mul_le_of_le_one_right (abs_nonneg _) ht.2.le)).trans hd
    change ‖x-u‖ ≤ _
    simpa [u] using hh
  let u := x - (EuclideanSpace.single 0 (x 0 - x 1/q.2.1) : V)
  refine ⟨u, ?_, ?_⟩
  · refine ⟨?_,?_,?_,?_,?_⟩ <;> simp [u,h, mul_div_cancel₀ _ ht0.ne'] <;> assumption
  change ‖x-u‖ ≤ _
  simpa [u] using hd

theorem held_trial (hq : q ∈ domain) (ht : q.2.1 = 1/2)
    (hl : f.loc = false) (hv : v ∈ cone (1/2) q.2.2 f)
    (hs : q.2.2 + v 2 ∈ Icc (-1:ℝ) 1) (hn : ‖v‖ ≤ 1/4) (hb : |b| ≤ 1/4)
    (hf : f.scale = false → f.fast = false → b = 0) :
    ∃ y : V, multiChart false q b y ∈ domain ∩ multiHolds f q ∧
      ‖y-v‖ ≤ 2*|b| + 16*‖v‖^2 := by
  have ht' : q.2.1 ∈ Ico (1/2 : ℝ) 1 := by rw [ht]; constructor <;> norm_num
  apply held_trial_closed hq ht' hl (by rwa [ht]) hs hn hb _ _ hf <;> linarith

theorem held_distance (hq : q ∈ domain) (ht : q.2.1 = 1/2)
    (hl : f.loc = false) (hz : z ∈ domain ∩ multiHolds f q)
    (hn : ‖multiCoord false q z‖ ≤ 1/4) (hm : |shift q z| ≤ 1/4) :
    ∃ u ∈ cone (1/2) q.2.2 f, ‖multiCoord false q z - u‖ ≤
      2*|shift q z| + 16*‖multiCoord false q z‖^2 := by
  have ht' : q.2.1 ∈ Ico (1/2 : ℝ) 1 := by rw [ht]; constructor <;> norm_num
  simpa only [ht] using held_distance_closed hq ht' hl hz hn hm

theorem cone_scale {t r : ℝ} (hv : v ∈ cone t r f) {a : ℝ} (ha : 0 ≤ a) :
    a • v ∈ cone t r f := by
  obtain ⟨hl,hs,hf,hr,hb⟩ := hv
  refine ⟨fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_⟩
  · simp [← hl h]; ring
  · simp [hs h]
  · simp [hf h]
  · simp [hr h]
  exact mul_nonneg ha (hb h)

end Asymptotics.FKMLCritical
