module

public import Asymptotics.Families.FKMLStretchGrowth
public import Asymptotics.Families.FKMLStretchStationary
public import Asymptotics.Families.FKMLStretchLog
import all Asymptotics.Families.FKMLStretchClose
import all Asymptotics.Families.FKMLMixedHeld
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularCone
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The projected slow-shape trial at the scale-only reference

## Deviations
Issue #114. Location and the fast shape are fixed at truth. The bounded
windows concern the reference scale and the projected slow score. No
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
    (hn : 0 < n) (hR : R / √(n : ℝ) ≤ 1 / 2)
    (hb : |(n : ℝ) ^ t * β| ≤ R) (hy : |y| ≤ R) :
    ‖stepSS β (y / √(n : ℝ))‖ ≤ 3 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1.le
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ t)] at hb
  have hb' : |β| ≤ R / √(n : ℝ) :=
    (le_div_iff₀' (by positivity)).mpr ((mul_le_mul_of_nonneg_right hs (abs_nonneg β)).trans hb)
  apply (stepSS_norm (hb'.trans hR) _).trans
  rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
  linarith only [hb', div_le_div_of_nonneg_right hy (sqrt_nonneg (n : ℝ)),
    show 3 * R / √(n : ℝ) = 3 * (R / √(n : ℝ)) by ring]

private theorem left_clear (hq : q ∈ domain) (ht : 0 < q.2.1) {p m : ℝ}
    (hm : 0 < 1 + m) (h : 0 < gap q.2.1 q.2.2 p + m) (x : ℝ) :
    (move q (stepSS m x)).1.1 - physical q p <
      (move q (stepSS m x)).1.2 / (move q (stepSS m x)).2.1 := by
  rw [stepSS_move _ _ _ hm, gap_physical ht, lower, unit]
  have hh := mul_pos hq.1 h
  dsimp only
  field_simp
  linarith only [hh]

private theorem held_move (d : Bool) (hq : q ∈ domain)
    (hd : side d a b = some (orient d q).2.1)
    (hz : z ∈ domain ∩ holds (some q.1.1) none a b) :
    let x := orient d q
    let v := orient d z
    move x (stepSS (z.1.2 / q.1.2 - 1) (v.2.2 - x.2.2)) = v := by
  intro x v
  have hm : v.1.1 = x.1.1 := by
    have h : z.1.1 = q.1.1 := hz.2.1.1
    cases d <;> simp [v, x, orient, h]
  have ht : v.2.1 = x.2.1 := by
    have h := ((fixed_holds d).mpr hz.2).2.1
    rw [hd] at h
    exact h
  have hx : x.1.2 = q.1.2 := by cases d <;> rfl
  have hv : v.1.2 = z.1.2 := by cases d <;> rfl
  have he : 0 < 1 + (z.1.2 / q.1.2 - 1) := by
    rw [add_sub_cancel]
    exact div_pos hz.1.1 hq.1
  rw [stepSS_move _ _ _ he, add_sub_cancel, add_sub_cancel, hx, mul_div_cancel₀ _ hq.1.ne',
    ← hm, ← ht, ← hv]

private theorem trial_comparison (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    {w : Ω} (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1)
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hz : z ∈ domain)
    (hmax : IsMaxOn (extendedTotal (observed s hq) logE n w)
      (domain ∩ holds (some q.1.1) none a b) z)
    {h k : ScoreSpace} (hz' : move (orient d q) h = orient d z)
    (hk : move (orient d q) k ∈ domain) (hμ : k 0 = 0) (ha : k 2 = 0)
    (hp : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w))
      (move (orient d q) h))
    (hp' : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w))
      (move (orient d q) k)) :
    (∑ i ∈ Finset.range n, logAt (orient d q) ((fromSide s d).obs i w) k) ≤
      ∑ i ∈ Finset.range n, logAt (orient d q) ((fromSide s d).obs i w) h := by
  let y := orient d (move (orient d q) k)
  have hy : y ∈ domain := orient_domain d hk
  have hy' : move (orient d q) k = orient d y := by cases d <;> simp [orient, y]
  have hyk : y ∈ holds (some q.1.1) none a b := by
    rw [← fixed_holds d, ← hy', hd, hr']
    cases d <;> simp [holds, allowed, move, hμ, ha, orient]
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
theorem stretch_trial_data (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hf : HeldFit s hq q.1.1 none a b Q)
    (hfB : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) B)
    {R : ℝ} (_hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, |scaledShift d q B n w| ≤ R → |targetLS s d q n w| ≤ R →
      let z := orient d q
      DataSS z (fun i ↦ (fromSide s d).obs i w) n
        ((Q n w).1.2 / q.1.2 - 1) ((B n w).1.2 / q.1.2 - 1)
        ((orient d (Q n w)).2.2 - z.2.2) (targetLS s d q n w / √(n : ℝ)) := by
  let z := orient d q
  have hz := orient_domain d hq
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  have hr1 : z.2.2 < 1 := by unfold z; linarith [hr.2]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2, hr1⟩
    exact ⟨hr1, ht.2⟩
  have hk : q ∈ holds (some q.1.1) none a b := by
    cases d <;> simp [side, orient] at hd hr' <;> simp [hd, hr', holds, allowed]
  let S := fromSide s d
  have hlim : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [sample_interior s, hf, hfB, Strong.held_mle hq (observed s hq),
    stretch_stationary s d hq ht hr hfB, slow_end_windows S hz.1 hr.2]
    with w hw hfit hfitB hstrong hB hwin
  have hconv := (hstrong _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
  filter_upwards [eventually_gt_atTop (0 : ℕ), hfit, hfitB, hB, hwin (3 * R), shape_recovery hr R,
    hlim.eventually (ge_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)),
    hconv.snd_nhds.fst_nhds.eventually_lt_const h₁.1,
    hconv.snd_nhds.snd_nhds.eventually_lt_const h₁.2]
    with n hn hF hFB href hW hre hlim' hₐ hᵦ hBR hT
  let m := (Q n w).1.2 / q.1.2 - 1
  let β := (B n w).1.2 / q.1.2 - 1
  let x := (orient d (Q n w)).2.2 - z.2.2
  let y := targetLS s d q n w / √(n : ℝ)
  have hmove : move z (stepSS m x) = orient d (Q n w) := held_move d hq hd hF.1
  have hdom : move z (stepSS m x) ∈ domain := hmove.symm ▸ orient_domain d hF.1.1
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hw i)]
    exact weight_pos hq (hw i)
  have h := isMaxOn_iff.mp hF.2 q ⟨hq, hk⟩
  rw [total_real _ _ _ _ htrue] at h
  have hpos := total_positive (observed s hq) n w hF.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  have hclear (i : ℕ) (hi : i < n) : 0 < gap z.2.1 z.2.2 (S.obs i w) + m := by
    let v := fittedProb (Q n w) (physical q (s.obs i w))
    have hv := fitted_spec hₐ hᵦ (hpos i hi)
    have he : physical (orient d (Q n w)) (mark d v) = physical z (S.obs i w) := by
      unfold z S
      rw [fromSide_obs s d hw i, orient_physical, orient_physical]
      exact congrArg (fun y ↦ if d then -y else y) hv.2
    have hy : (orient d (Q n w)).2.1 = z.2.1 := by
      have ha := ((fixed_holds d).mpr hF.1.2).2.1
      rw [hd] at ha
      exact ha
    have hy0 := hy.trans_gt ht0
    have hy' := orient_domain d hF.1.1
    have hp := mark_mem d hv.1
    have hg := (rpow_pos_of_pos hp.1 (orient d (Q n w)).2.1).trans_le
      (power_le_gap hy0 hy'.2.2 ⟨hp.1.le, hp.2⟩)
    have hs : shift z (orient d (Q n w)) = m := stretch_shift d hq ht0 hd hF.1.2
    rw [← hs, fit_gap hz ht0 hy0 he]
    exact div_pos (mul_pos (div_pos hy'.1 hy0) hg) (div_pos hz.1 ht0)
  have hdens (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (move z (stepSS m x)) := by
    rw [slow_density s d hq hw _ hF.1.1 hmove i]
    exact hpos i hi
  obtain ⟨hshift, u, hu, hsum⟩ := href
  refine ⟨hdom, hdens, hclear, u, hu, ?_⟩
  have htarget : z.2.2 = -1 → 0 ≤ targetLS s d q n w := by
    intro he
    simp [targetLS, slowProjection, show (orient d q).2.2 = -1 from he]
  have hβ : 0 < 1 + β := by
    unfold β
    rw [add_sub_cancel]
    exact div_pos hFB.1.1.1 hq.1
  have hy : move z (stepSS β y) ∈ domain := by
    rw [stepSS_move _ _ _ hβ]
    refine ⟨mul_pos hz.1 hβ, hz.2.1, ?_⟩
    unfold y
    rw [div_eq_inv_mul]
    exact hre _ hT htarget
  have hnorm : ‖stepSS β y‖ ≤ 3 * R / √(n : ℝ) := by
    apply trial_size (t := z.2.1) ht hn hlim' _ hT
    unfold scaledShift at hBR
    rwa [hshift] at hBR
  have hypos (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (move z (stepSS β y)) := by
    obtain ⟨hui, hei⟩ := hu i hi
    have hg := (rpow_pos_of_pos hui.1 z.2.1).trans_le (power_le_gap ht0 hz.2.2
      ⟨hui.1.le, hui.2⟩)
    have hgc := hei.trans_gt (mul_pos hβ hg)
    obtain ⟨v, hv, hev⟩ := hW _ hnorm hy i hi (.inr (left_clear hz ht0 hβ hgc y))
    rw [← hev, density_on hy hv]
    exact weight_pos hy hv
  have hcmp := trial_comparison s d hq hw hd hr' hF.1.1 hF.2 hmove hy
    (by simp [stepSS, scaleAxisSS, slowAxis]) (by simp [stepSS, scaleAxisSS, slowAxis])
    hdens hypos
  refine stretch_loss_growth S z ht hr hn w u m β x y ?_ ?_ hsum hcmp
  · intro he
    unfold x
    rw [he]
    exact sub_nonneg.mpr (orient_domain d hF.1.1).2.2.1
  unfold y
  rw [mul_div_cancel₀ _ (by positivity)]
  rfl

end Asymptotics.FKMLMixed
