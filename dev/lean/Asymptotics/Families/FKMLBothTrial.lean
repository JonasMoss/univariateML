module

public import Asymptotics.Families.FKMLBothGrowth
public import Asymptotics.Families.FKMLBothStationary
public import Asymptotics.Families.FKMLSlowWindow
public import Asymptotics.Families.FKMLSlowSlice
import all Asymptotics.Families.FKMLMixedHeld
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularCone
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The projected slow-shape trial at the fast-shape reference

## Deviations
Issue #114. Location and scale are fixed at truth. The bounded
windows concern the reference shift and the projected slow score. No
convergence rate is imposed on the joint global fit.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {a b : Option ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q B : ℕ → Ω → Chart} {n : ℕ} {R : ℝ}

private theorem trial_size {t β y : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hn : 0 < n)
    (hb : |(n : ℝ) ^ t * β| ≤ R) (hy : |y| ≤ R) :
    ‖stepBoth β (y / √(n : ℝ))‖ ≤ 2 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1.le
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ t)] at hb
  have hb' : |β| ≤ R / √(n : ℝ) :=
    (le_div_iff₀' (by positivity)).mpr ((mul_le_mul_of_nonneg_right hs (abs_nonneg β)).trans hb)
  apply (stepBoth_norm _ _).trans
  rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
  linarith only [hb', div_le_div_of_nonneg_right hy (sqrt_nonneg (n : ℝ)),
    show 2 * R / √(n : ℝ) = 2 * (R / √(n : ℝ)) by ring]

private theorem gap_pos {t r u : ℝ} (ht : 0 < t) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hu : u ∈ Ioo (0 : ℝ) 1) : 0 < 1 + t * quantile t r u := by
  have h := (rpow_pos_of_pos hu.1 t).trans_le (power_le_gap ht hr ⟨hu.1.le, hu.2⟩)
  rw [← true_gap ht] at h
  exact h

private theorem left_clear (hq : q ∈ domain) {p m : ℝ}
    (ht : 0 < q.2.1 + m) (h : 0 < 1 + (q.2.1 + m) * quantile q.2.1 q.2.2 p) (x : ℝ) :
    (move q (stepBoth m x)).1.1 - physical q p <
      (move q (stepBoth m x)).1.2 / (move q (stepBoth m x)).2.1 := by
  rw [stepBoth_move]
  dsimp only
  rw [lt_div_iff₀ ht]
  unfold physical
  unfold quantile at h
  linarith only [mul_pos hq.1 h]

private theorem trial_comparison (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    {w : Ω} (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1)
    (hz : z ∈ domain)
    (hmax : IsMaxOn (extendedTotal (observed s hq) logE n w)
      (domain ∩ holds (some q.1.1) (some q.1.2) none none) z)
    {h k : ScoreSpace} (hz' : move (orient d q) h = orient d z)
    (hk : move (orient d q) k ∈ domain) (hμ : k 0 = 0) (ha : k 1 = 0)
    (hp : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w))
      (move (orient d q) h))
    (hp' : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w))
      (move (orient d q) k)) :
    (∑ i ∈ Finset.range n, logAt (orient d q) ((fromSide s d).obs i w) k) ≤
      ∑ i ∈ Finset.range n, logAt (orient d q) ((fromSide s d).obs i w) h := by
  let y := orient d (move (orient d q) k)
  have hy : y ∈ domain := orient_domain d hk
  have hy' : move (orient d q) k = orient d y := by cases d <;> simp [orient, y]
  have hyk : y ∈ holds (some q.1.1) (some q.1.2) none none := by
    cases d <;> simp [holds, allowed, y, move, hμ, ha, orient]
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
theorem both_trial_data (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hf : HeldFit s hq q.1.1 (some q.1.2) none none Q)
    (hfB : HeldFit s hq q.1.1 (some q.1.2) a b B)
    {R : ℝ} (_hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, |scaledShift d q B n w| ≤ R → |targetLS s d q n w| ≤ R →
      let z := orient d q
      DataBoth z (fun i ↦ (fromSide s d).obs i w) n
        ((orient d (Q n w)).2.1 - z.2.1) ((orient d (B n w)).2.1 - z.2.1)
        ((orient d (Q n w)).2.2 - z.2.2) (targetLS s d q n w / √(n : ℝ)) := by
  let z := orient d q
  have hz := orient_domain d hq
  have hk : q ∈ holds (some q.1.1) (some q.1.2) none none := by simp [holds, allowed]
  let S := fromSide s d
  filter_upwards [sample_interior s, hf, held_fast_stationary s d hq ht hr hk (by simp [side]) hf,
    both_stationary s d hq ht hr hd hs hfB, slow_end_windows S hz.1 hr.2]
    with w hw hfit hstat hB hwin
  filter_upwards [eventually_gt_atTop (0 : ℕ), hfit, hstat, hB, hwin (2 * R), shape_recovery hr R]
    with n hn hF hS href hW hre hBR hT
  let m := (orient d (Q n w)).2.1 - z.2.1
  let β := (orient d (B n w)).2.1 - z.2.1
  let x := (orient d (Q n w)).2.2 - z.2.2
  let y := targetLS s d q n w / √(n : ℝ)
  have h₀ : (orient d (Q n w)).1 = z.1 := by
    have he : (Q n w).1 = q.1 := Prod.ext hF.1.2.1.1 hF.1.2.1.2
    cases d <;> simp [orient, z, he]
  have hmove : move z (stepBoth m x) = orient d (Q n w) := by
    rw [stepBoth_move]
    unfold m x
    rw [add_sub_cancel, add_sub_cancel, ← h₀]
  have hdom : move z (stepBoth m x) ∈ domain := hmove.symm ▸ orient_domain d hF.1.1
  have hclear (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (move z (stepBoth m x)) ∧
      0 < 1 + (z.2.1 + m) * quantile z.2.1 z.2.2 (S.obs i w) := by
    let v := mark d (fittedProb (Q n w) (physical q (s.obs i w)))
    have hv : v ∈ Ioo (0 : ℝ) 1 := mark_mem d (hS.2.1 i hi).1
    have hphys : physical (orient d (Q n w)) v = physical z (S.obs i w) := by
      unfold z S v
      rw [fromSide_obs s d hw, orient_physical, orient_physical, (hS.2.1 i hi).2]
    have hdz := orient_domain d hF.1.1
    constructor
    · rw [hmove, ← hphys, density_on hdz hv]
      exact weight_pos hdz hv
    simp only [physical, h₀, add_right_inj] at hphys
    have heq : quantile (orient d (Q n w)).2.1 (orient d (Q n w)).2.2 v =
        quantile z.2.1 z.2.2 (S.obs i w) := mul_left_cancel₀ hz.1.ne' hphys
    unfold m
    rw [add_sub_cancel, ← heq]
    exact gap_pos hS.1.1 hdz.2.2 hv
  obtain ⟨hb, hshift, u, hu, hsum⟩ := href
  refine ⟨hdom, fun i hi ↦ (hclear i hi).1, fun i hi ↦ (hclear i hi).2, u, hu, ?_⟩
  have htarget : z.2.2 = -1 → 0 ≤ targetLS s d q n w := by
    intro he
    simp [targetLS, slowProjection, show (orient d q).2.2 = -1 from he]
  have hβ : z.2.1 + β ∈ Ioo (0 : ℝ) 1 := by
    unfold β
    rwa [add_sub_cancel]
  have hy : move z (stepBoth β y) ∈ domain := by
    rw [stepBoth_move]
    refine ⟨hz.1, ⟨by linarith [hβ.1], hβ.2.le⟩, ?_⟩
    unfold y
    rw [div_eq_inv_mul]
    exact hre _ hT htarget
  have hnorm : ‖stepBoth β y‖ ≤ 2 * R / √(n : ℝ) := by
    apply trial_size (t := z.2.1) ht hn _ hT
    unfold β z
    rw [hshift, ← mul_assoc, mul_neg, abs_mul, abs_neg, abs_of_pos hb.1]
    exact (mul_le_of_le_one_right (abs_nonneg _) hb.2.le).trans hBR
  have hypos (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (move z (stepBoth β y)) := by
    obtain ⟨hui, hei⟩ := hu i hi
    have hgc := gap_pos hβ.1 hz.2.2 hui
    rw [hei] at hgc
    obtain ⟨v, hv, hev⟩ := hW _ hnorm hy i hi (.inr (left_clear hz hβ.1 hgc y))
    rw [← hev, density_on hy hv]
    exact weight_pos hy hv
  have hcmp := trial_comparison s d hq hw hF.1.1 hF.2 hmove hy
    (by simp [stepBoth, fastAxisBoth, slowAxis]) (by simp [stepBoth, fastAxisBoth, slowAxis])
    (fun i hi ↦ (hclear i hi).1) hypos
  refine both_loss_growth S z ht hr hn w u m β x y ?_ ?_ hsum hcmp
  · intro he
    unfold x
    rw [he]
    exact sub_nonneg.mpr (orient_domain d hF.1.1).2.2.1
  unfold y
  rw [mul_div_cancel₀ _ (by positivity)]
  rfl

end Asymptotics.FKMLMixed
