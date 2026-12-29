module

public import Asymptotics.Families.FKMLContactGapAffinityCDF
public import Asymptotics.Basic.LogWindowPower
import all Asymptotics.Families.FKMLGlobalAffinity
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Linear affinity loss for a displaced lower FKML support, issue #142 -/

public section
noncomputable section
open Set Filter Topology MeasureTheory Real Asymptotics.AffinityWindow
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t p B : ℝ} {z : Chart}

private theorem left_mass (ht : t ∈ Ico (-1:ℝ) 1) (hz : z ∈ domain)
    (hp : p ∈ Ioo (0:ℝ) 1) (he : physical z p ≤ 0) :
    p ≤ 2 * affinityLoss (trueParam 1 t) z := by
  let q := trueParam 1 t
  have hq : q ∈ domain := ⟨one_pos,⟨by norm_num [q,trueParam],le_rfl⟩,ht.1,ht.2.le⟩
  let H := fun x ↦ (√(density x q) - √(density x z))^2
  have hH : Integrable H := ((sqrt_mem hq).sub (sqrt_mem hz)).integrable_sq
  have hh : (∫ x in Iic (physical z p), H x) ≤ 2 * affinityLoss q z := by
    have h := integral_mono_measure (Measure.restrict_le_self (s:=Iic (physical z p)) (μ:=volume))
      (ae_of_all _ fun x ↦ sq_nonneg (√(density x q) - √(density x z))) hH
    exact h.trans_eq (Strong.hellinger_identity hq hz)
  apply le_trans _ hh
  conv_lhs => rw [← density_cdf hz hp]
  apply le_of_eq
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem measurableSet_Iic,ae_restrict_of_ae (volume.ae_ne 0)] with x hx hne
  have hx' : x < 0 := lt_of_le_of_ne ((mem_Iic.mp hx).trans he) hne
  have hd : density x q = 0 := by
    have hn : ¬ ∃ u ∈ Ioo (0:ℝ) 1, physical q u = x := by
      rintro ⟨u,hu,rfl⟩
      have h := power_le_gap one_pos ⟨ht.1,ht.2.le⟩ ⟨hu.1.le,hu.2⟩
      rw [rpow_one] at h
      rw [show q = trueParam 1 t from rfl,true_gap one_pos] at hx'
      exact (hu.1.trans_le h).not_ge hx'.le
    rw [density,dite_eq_right hn]
    simp [contact,q,trueParam,ht.2.ne,hne]
  simp only [H,hd,sqrt_zero,zero_sub,neg_sq,sq_sqrt (density_nonneg hz x)]

private theorem power_bound (_hB : 0 < B) :
    ∀ᶠ n : ℕ in atTop, ∀ p ∈ Ioo (0:ℝ) 1, p ≤ 1/2 → (n:ℝ)⁻¹ ≤ 32*p →
      ∀ a : ℝ, |a-1| ≤ B*logWindow n → p^a ≤ 2*p := by
  have h2 : 0 < log 2 := log_pos (by norm_num)
  filter_upwards [logWindow_power (a:=2) (b:=1/8) (by norm_num) (by norm_num)
    (by norm_num) (B / log 2),
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (32:ℝ))]
    with n hn hN p hp hp' hnp a ha
  have hN' : 32 ≤ (n:ℝ) := hN
  have h0 : 0 < (n:ℝ) := by linarith
  have hmin : (n:ℝ)^(-(2:ℝ)) ≤ min p (1-p) := by
    rw [rpow_neg h0.le,rpow_two,min_eq_left (by linarith : p ≤ 1-p)]
    rw [inv_le_iff_one_le_mul₀ (by positivity)]
    rw [inv_le_iff_one_le_mul₀ h0] at hnp
    nlinarith [mul_le_mul_of_nonneg_right hN' (mul_pos hp.1 h0).le]
  have hg := (hn p hp hmin).trans_le (rpow_le_one
    (le_min hp.1.le (sub_nonneg.mpr hp.2.le)) ((min_le_left _ _).trans hp.2.le) (by norm_num))
  have hm : B*logWindow n*|log p| ≤ log 2 := by
    rw [div_mul_eq_mul_div,div_mul_eq_mul_div,div_lt_iff₀ h2,one_mul] at hg
    apply le_trans _ hg.le
    apply mul_le_mul_of_nonneg_left _ ((abs_nonneg _).trans ha)
    nlinarith [abs_nonneg (log (1-p)),sq_nonneg (|log p|+|log (1-p)|-1)]
  have hh := (mul_le_mul_of_nonneg_right ha (abs_nonneg (log p))).trans hm
  rw [← abs_mul] at hh
  have h := exp_le_exp.mpr ((le_abs_self _).trans hh)
  rw [exp_log (by norm_num : (0:ℝ)<2),mul_comm,← rpow_def_of_pos hp.1,rpow_sub_one hp.1.ne',
    div_le_iff₀ hp.1] at h
  exact h

theorem support_deficit (ht : t ∈ Ico (-1:ℝ) 1) :
    ∃ R > (0:ℝ), ∃ c > (0:ℝ), ∀ B > (0:ℝ), ∀ᶠ n : ℕ in atTop,
      ∀ z ∈ domain ∩ Metric.ball (trueParam 1 t) R, ‖z-trueParam 1 t‖ ≤ B*logWindow n →
        (n:ℝ)⁻¹ ≤ -(z.1.1-z.1.2/z.2.1) →
        (∫ x, rootRatio density (trueParam 1 t) z x ∂Strong.law (trueParam 1 t)) ≤
          1-c*(-(z.1.1-z.1.2/z.2.1)) := by
  refine ⟨1/2,by norm_num,1/64,by norm_num,?_⟩
  intro B hB
  filter_upwards [power_bound hB,eventually_gt_atTop (0:ℕ)] with n hn hn' z hz hb hd
  have hnear := hz.2
  rw [Metric.mem_ball,dist_eq_norm] at hnear
  have hμ : |z.1.1-1| < 1/2 := (norm_fst_le _).trans_lt ((norm_fst_le _).trans_lt hnear)
  have hσ : |z.1.2-1| < 1/2 := (norm_snd_le _).trans_lt ((norm_fst_le _).trans_lt hnear)
  have ha : |z.2.1-1| ≤ ‖z-trueParam 1 t‖ := (norm_fst_le _).trans (norm_snd_le (z-trueParam 1 t))
  have ha' : 1/2 < z.2.1 := by linarith [(abs_lt.mp (ha.trans_lt hnear)).1]
  have ha₀ : 0 < z.2.1 := by linarith
  have hσ' : z.1.2 ≤ 2 := by linarith [(abs_lt.mp hσ).2]
  have hdiv : z.1.2 / z.2.1 ≤ 4 := (div_le_iff₀ ha₀).mpr (by linarith)
  let p := -(z.1.1-z.1.2/z.2.1)/32
  have hd' : (n:ℝ)⁻¹ ≤ 32*p := by unfold p; linarith
  have hp₀ : 0 < p := by linarith [show 0 < (n:ℝ)⁻¹ by positivity]
  have hp' : p ≤ 1/2 := by unfold p; linarith [(abs_lt.mp hμ).1]
  have hp : p ∈ Ioo (0:ℝ) 1 := ⟨hp₀,by linarith⟩
  have hg := hn p hp hp' hd' _ (ha.trans hb)
  have hx : p^z.2.1 / z.2.1 ≤ 4*p := by
    rw [div_le_iff₀ ha₀]
    nlinarith
  have ho : tail z.2.2 (1-p) ≤ 2*p := by
    apply (FKMLWindows.opposite_bounds hz.1.2.2.1 hz.1.2.2.2 hp₀.le hp.2).2.trans
    rw [div_le_iff₀ (sub_pos.mpr hp.2)]
    nlinarith
  have he : physical z p ≤ 0 := by
    rw [physical,show tail z.2.1 p = (1-p^z.2.1)/z.2.1 by rw [tail,ite_eq_right ha₀.ne'],
      sub_div, ← sub_add, mul_add,mul_sub,← mul_div_assoc,mul_one]
    have h := mul_le_mul_of_nonneg_left (add_le_add ho hx) hz.1.1.le
    have h' := mul_le_mul_of_nonneg_right hσ' (by positivity : 0 ≤ 2*p+4*p)
    have hp'' : z.1.1-z.1.2/z.2.1 = -32*p := by unfold p; ring
    linarith
  have h := left_mass ht hz.1 hp he
  unfold affinityLoss p at h
  linarith

end Asymptotics.FKMLContact
