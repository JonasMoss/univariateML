module

public import Asymptotics.Families.FKMLShiftData
public import Asymptotics.Families.FKMLShiftClose
public import Asymptotics.Families.FKMLShiftGrowth
public import Asymptotics.Families.FKMLShiftStationary
import all Asymptotics.Families.FKMLRegularCone
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A feasible slow-shape trial at the location-only optimum

## Deviations
Issue #114. The fast shape and scale are fixed at truth. The reference
location and projected slow score are restricted to bounded windows.
Only eventual global optimality of the two fits is assumed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {a b : Option ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q B : ℕ → Ω → Chart} {n : ℕ} {R : ℝ}

private theorem trial_norm (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hn : 0 < n) (he : shift q z = -(q.2.1 * locStep q z))
    (hb : |(n : ℝ) ^ q.2.1 * shift q z| ≤ R) {y : ℝ} (hy : |y| ≤ R) :
    ‖stepLS (locStep q z) (y / √(n : ℝ))‖ ≤ 3 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ q.2.1 := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1.le
  rw [he, abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ q.2.1),
    abs_neg, abs_mul, abs_of_pos ht0] at hb
  apply (stepLS_norm _ _).trans
  rw [abs_div, abs_of_nonneg (sqrt_nonneg _), le_div_iff₀ (by positivity),
    add_mul, div_mul_cancel₀ _ (by positivity)]
  have h₁ := mul_le_mul_of_nonneg_right hs (abs_nonneg (locStep q z))
  have h₂ := mul_le_mul_of_nonneg_right ht.1.le
    (show 0 ≤ (n : ℝ) ^ q.2.1 * |locStep q z| by positivity)
  linarith only [h₁, h₂, hb, hy]

private theorem left_clear (hq : q ∈ domain) (ht : 0 < q.2.1) {p m : ℝ}
    (h : 0 < gap q.2.1 q.2.2 p - q.2.1 * m) (x : ℝ) :
    (move q (stepLS m x)).1.1 - physical q p <
      (move q (stepLS m x)).1.2 / (move q (stepLS m x)).2.1 := by
  rw [stepLS_move, gap_physical ht, lower, unit]
  have hh := mul_pos hq.1 h
  dsimp only
  field_simp
  linarith only [hh]

private theorem held_move (d : Bool) (hq : q ∈ domain)
    (hd : side d a b = some (orient d q).2.1)
    (hz : z ∈ holds none (some q.1.2) a b) :
    let x := orient d q
    let y := orient d z
    move x (stepLS (locStep x y) (y.2.2 - x.2.2)) = y := by
  intro x y
  have hσ : y.1.2 = x.1.2 := by
    have h : z.1.2 = q.1.2 := hz.1.2
    cases d <;> simp [y, x, orient, h]
  have ht : y.2.1 = x.2.1 := by
    have h := ((orient_holds d).mpr hz).2.1
    rw [hd] at h
    exact h
  have hs : 0 < x.1.2 := (orient_domain d hq).1
  rw [stepLS_move, locStep, mul_div_cancel₀ _ hs.ne', add_sub_cancel, add_sub_cancel,
    ← hσ, ← ht]

private theorem fit_clear (hq : q ∈ domain) (ht : 0 < q.2.1) {p m x : ℝ}
    (hz : move q (stepLS m x) ∈ domain) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (move q (stepLS m x)) u = physical q p) :
    0 < density (physical q p) (move q (stepLS m x)) ∧
      0 < gap q.2.1 q.2.2 p - q.2.1 * m := by
  constructor
  · rw [← he, density_on hz hu]
    exact weight_pos hz hu
  rw [stepLS_move] at he hz
  have h := fit_gap hq ht (by exact ht) he
  have hσ := hq.1
  have hgap := (rpow_pos_of_pos hu.1 q.2.1).trans_le
    (power_le_gap ht hz.2.2 ⟨hu.1.le, hu.2⟩)
  rw [shift_locStep (z := ((q.1.1 + q.1.2 * m, q.1.2), q.2.1, q.2.2 + x)) hq ht rfl rfl,
    locStep] at h
  simp only [add_sub_cancel_left, mul_div_cancel_left₀ _ hσ.ne', unit] at h
  rw [← sub_eq_add_neg] at h
  rw [h]
  exact div_pos (mul_pos (div_pos hσ ht) hgap) (div_pos hσ ht)

private theorem trial_comparison (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    {w : Ω} (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1)
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hz : z ∈ domain)
    (hmax : IsMaxOn (extendedTotal (observed s hq) logE n w)
      (domain ∩ holds none (some q.1.2) a b) z)
    {h k : ScoreSpace} (hz' : move (orient d q) h = orient d z)
    (hk : move (orient d q) k ∈ domain) (hσ : k 1 = 0) (ha : k 2 = 0)
    (hp : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w))
      (move (orient d q) h))
    (hp' : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w))
      (move (orient d q) k)) :
    (∑ i ∈ Finset.range n, logAt (orient d q) ((fromSide s d).obs i w) k) ≤
      ∑ i ∈ Finset.range n, logAt (orient d q) ((fromSide s d).obs i w) h := by
  let y := orient d (move (orient d q) k)
  have hy : y ∈ domain := orient_domain d hk
  have hy' : move (orient d q) k = orient d y := by cases d <;> simp [orient, y]
  have hyk : y ∈ holds none (some q.1.2) a b := by
    rw [← orient_holds d, ← hy', hd, hr']
    cases d <;> simp [holds, allowed, move, hσ, ha, orient]
  have hzpos (i : ℕ) (hi : i < n) : 0 < density ((observed s hq).obs i w) z := by
    rw [← slow_density s d hq hw z hz hz' i]
    exact hp i hi
  have hypos (i : ℕ) (hi : i < n) : 0 < density ((observed s hq).obs i w) y := by
    rw [← slow_density s d hq hw y hy hy' i]
    exact hp' i hi
  have hcmp := isMaxOn_iff.mp hmax y ⟨hy, hyk⟩
  rwa [slow_total s d hq hw y hy hy' hypos, slow_total s d hq hw z hz hz' hzpos,
    EReal.coe_le_coe_iff] at hcmp

variable [IsProbabilityMeasure P]

/-- The projected trial shares the reference endpoint. Its right support
is eventually guaranteed on bounded windows by the slow-end estimate. -/
theorem trial_data (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hf : GlobalFit s hq (some q.1.2) a b Q)
    (hfB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B)
    {R : ℝ} (_hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, |scaledShift d q B n w| ≤ R → |targetLS s d q n w| ≤ R →
      let z := orient d q
      DataLS z (fun i ↦ (fromSide s d).obs i w) n
        (locStep z (orient d (Q n w))) (locStep z (orient d (B n w)))
        ((orient d (Q n w)).2.2 - z.2.2) (targetLS s d q n w / √(n : ℝ)) := by
  let z := orient d q
  have hz := orient_domain d hq
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  have hr1 : z.2.2 < 1 := by unfold z; linarith [hr.2]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2, hr1⟩
    exact ⟨hr1, ht.2⟩
  have hk : q ∈ holds none (some q.1.2) a b := by
    cases d <;> simp [side, orient] at hd hr' <;> simp [hd, hr', holds, allowed]
  let S := fromSide s d
  filter_upwards [sample_interior s, hf, global_stationary s hq h₁.1 h₁.2 hk hf,
    ref_stationary s d hq ht hr hfB, slow_end_windows S hz.1 hr.2] with w hw hfit hstat hB hwin
  filter_upwards [eventually_gt_atTop (0 : ℕ), hfit, hstat, hB,
    hwin (3 * R), shape_recovery hr R] with n hn hF hS href hW hre hBR hT
  let m := locStep z (orient d (Q n w))
  let β := locStep z (orient d (B n w))
  let x := (orient d (Q n w)).2.2 - z.2.2
  let y := targetLS s d q n w / √(n : ℝ)
  have hmove : move z (stepLS m x) = orient d (Q n w) := held_move d hq hd hF.1.2
  have hdom : move z (stepLS m x) ∈ domain := hmove.symm ▸ orient_domain d hF.1.1
  have hclear (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (move z (stepLS m x)) ∧
      0 < gap z.2.1 z.2.2 (S.obs i w) - z.2.1 * m := by
    obtain ⟨hu, he⟩ := hS.1 i hi
    apply fit_clear hz ht0 hdom (mark_mem d hu)
    rw [fromSide_obs s d hw i, hmove, orient_physical, orient_physical, he]
  obtain ⟨hshift, u, hu, hsum⟩ := href
  refine ⟨hdom, fun i hi ↦ (hclear i hi).1, fun i hi ↦ (hclear i hi).2, u, hu, ?_⟩
  have htarget : z.2.2 = -1 → 0 ≤ targetLS s d q n w := by
    intro he
    simp [targetLS, slowProjection, show (orient d q).2.2 = -1 from he]
  have hy : move z (stepLS β y) ∈ domain := by
    rw [stepLS_move]
    refine ⟨hz.1, hz.2.1, ?_⟩
    unfold y
    rw [div_eq_inv_mul]
    exact hre _ hT htarget
  have hnorm : ‖stepLS β y‖ ≤ 3 * R / √(n : ℝ) := trial_norm ht hn hshift hBR hT
  have hypos (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (move z (stepLS β y)) := by
    obtain ⟨hui, hei⟩ := hu i hi
    have hg := (rpow_pos_of_pos hui.1 z.2.1).trans_le (power_le_gap ht0 hz.2.2
      ⟨hui.1.le, hui.2⟩)
    rw [hei] at hg
    obtain ⟨v, hv, hev⟩ := hW _ hnorm hy i hi (.inr (left_clear hz ht0 hg y))
    rw [← hev, density_on hy hv]
    exact weight_pos hy hv
  have hcmp := trial_comparison s d hq hw hd hr' hF.1.1 hF.2 hmove hy
    (by simp [stepLS, locAxis, slowAxis]) (by simp [stepLS, locAxis, slowAxis])
    (fun i hi ↦ (hclear i hi).1) hypos
  refine loss_growth S z ht hr hn w u m β x y ?_ ?_ hsum hcmp
  · intro he
    unfold x
    rw [he]
    exact sub_nonneg.mpr (orient_domain d hF.1.1).2.2.1
  unfold y
  rw [mul_div_cancel₀ _ (by positivity)]
  rfl

end Asymptotics.FKMLMixed
