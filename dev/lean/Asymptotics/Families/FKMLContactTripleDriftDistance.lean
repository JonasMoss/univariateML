module

public import Asymptotics.Families.FKMLContactGapScaleDistance
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Families.FKMLContactGapOpposite
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing distances after changing scale and shape at FKML contact

Issue #142. Perform the comparison in the direction that contracts the
distance, so that the intermediate probability never exceeds one.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

variable {δ : ℝ}

private theorem image_scaled {b s v : ℝ} (hb : 0 < b) (hs : s ∈ Ioc (0:ℝ) 1)
    (hv : v ∈ Ioc (0:ℝ) 1) :
    ∃ w ∈ Ioc (0:ℝ) 1, s*(gap b 1 v/b) = gap (b/s) 1 w/(b/s) := by
  have hs0 := hs.1
  have h : gap b 1 v = v^b+b*v := by simp [gap,FKMLWindows.opposite]
  have hg : gap b 1 v ≤ 1+b/s := by
    rw [h]
    exact add_le_add (rpow_le_one hv.1.le hv.2 hb.le)
      ((mul_le_of_le_one_right hb.le hv.2).trans (le_div_self hb.le hs0 hs.2))
  suffices ∃ w ∈ Ioc (0:ℝ) 1, gap (b/s) 1 w = gap b 1 v by
    obtain ⟨w,hw,he⟩ := this
    exact ⟨w,hw,by rw [he];field_simp⟩
  rcases hg.eq_or_lt with he|he
  · exact ⟨1,⟨one_pos,le_rfl⟩,by rw [he];simp [gap,FKMLWindows.opposite]⟩
  have hp := hv.1
  obtain ⟨w,hw,he⟩ := solve_gap (div_pos hb hs0) one_pos
    (show gap b 1 v ∈ Ioo (0:ℝ) (1+(b/s)/1) from
      ⟨by rw [h];positivity,by rwa [div_one]⟩)
  exact ⟨w,⟨hw.1,hw.2.le⟩,he⟩

@[expose] def reciprocalBox (δ a : ℝ) := a ∈ Ioo (0:ℝ) 1 ∧ 1/a ∈ Icc (1+δ) 4

private theorem contract_both (hδ : 0 < δ) :
    ∃ K > (0:ℝ), ∀ a b s : ℝ, reciprocalBox δ a → reciprocalBox δ b →
      reciprocalBox δ (b/s) → s ∈ Ioc (1/2:ℝ) 1 →
      ∀ u ∈ Ioc (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1, ∀ d,
      d = gap a 1 u/a → d = s*(gap b 1 v/b) →
      |d*(-a*leftScore a 1 u) - d*(-b*leftScore b 1 v)| ≤
        K*(|1/a-s/b|+|s-1|) := by
  obtain ⟨J,hJ,hj⟩ := distance_comparison hδ
  obtain ⟨L,hL,hl⟩ := scaled_distance_comparison hδ
  refine ⟨J+L,by positivity,?_⟩
  intro a b s ha hb hc hs u hu v hv d h₁ h₂
  have hs' : 0 < s := by linarith [hs.1]
  obtain ⟨w,hw,h₃⟩ := image_scaled hb.1.1 ⟨hs',hs.2⟩ hv
  have h₄ := h₂.trans h₃
  let c := b/s
  have he : 1/c = s/b := by simp [c]
  have hh : |d*(-a*leftScore a 1 u)-d*(-c*leftScore c 1 w)| ≤ J*|1/a-s/b| := by
    rw [← he]
    rcases le_total (1/c) (1/a) with h|h
    · rw [abs_of_nonneg (sub_nonneg.mpr h)]
      exact (hj a ha.1 c hc.1 hc.2.1 h ha.2.2 u hu w hw d h₁ h₄).2
    rw [abs_sub_comm,abs_sub_comm (1/a),abs_of_nonneg (sub_nonneg.mpr h)]
    exact (hj c hc.1 a ha.1 ha.2.1 h hc.2.2 w hw u hu d h₄ h₁).2
  have hh' := hl (1-s) ⟨by linarith [hs.2],by linarith [hs.1]⟩ c b hc.1.1 hb.1.1 hc.2.1
    hb.2.2 (by rw [sub_sub_cancel,he]) w hw v hv d h₄ (by rw [sub_sub_cancel,h₂])
  apply (abs_sub_le _ (d*(-c*leftScore c 1 w)) _).trans
  rw [abs_sub_comm s,abs_of_nonneg (sub_nonneg.mpr hs.2)]
  linarith only [hh,hh',mul_nonneg hL.le (abs_nonneg (1/a-s/b)),
    mul_nonneg hJ.le (sub_nonneg.mpr hs.2)]

theorem triple_distance (hδ : 0 < δ) :
    ∃ K > (0:ℝ), ∀ a b s : ℝ, reciprocalBox δ a → reciprocalBox δ b →
      reciprocalBox δ (b/s) → reciprocalBox δ (a*s) → s ∈ Ioo (1/2:ℝ) 2 →
      ∀ u ∈ Ioc (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1, ∀ d,
      d = gap a 1 u/a → d = s*(gap b 1 v/b) →
      |d*(-a*leftScore a 1 u) - d*(-b*leftScore b 1 v)| ≤
        K*(|1/a-s/b|+|s-1|) := by
  obtain ⟨K,hK,h⟩ := contract_both hδ
  refine ⟨K,hK,?_⟩
  intro a b s ha hb hc he hs u hu v hv d h₁ h₂
  rcases le_total s 1 with hl|hl
  · exact h a b s ha hb hc ⟨hs.1,hl⟩ u hu v hv d h₁ h₂
  have hs0 : 0 < s := by linarith
  have hsi : s⁻¹ ∈ Ioc (1/2:ℝ) 1 := by
    rw [mem_Ioc]
    exact ⟨one_div_lt_one_div_of_lt hs0 hs.2 |>.trans_eq (one_div s),
      inv_le_one_of_one_le₀ hl⟩
  have h' := h b a s⁻¹ hb ha (by rwa [div_inv_eq_mul]) hsi v hv u hu (d/s)
    (by rw [h₂,mul_div_cancel_left₀ _ hs0.ne']) (by rw [h₁,inv_mul_eq_div])
  have h'' := mul_le_mul_of_nonneg_left h' hs0.le
  rw [← abs_of_pos hs0,← abs_mul,abs_of_pos hs0,mul_sub,← mul_assoc s,← mul_assoc s,
    mul_div_cancel₀ _ hs0.ne',mul_left_comm s K,mul_add,← abs_of_pos hs0,← abs_mul,← abs_mul,
    abs_of_pos hs0,mul_sub,mul_sub,mul_one_div,← mul_div_assoc,mul_inv_cancel₀ hs0.ne',
    mul_one,abs_sub_comm (s/b),abs_sub_comm (1:ℝ) s] at h''
  rw [abs_sub_comm]; exact h''

end Asymptotics.FKMLContact
