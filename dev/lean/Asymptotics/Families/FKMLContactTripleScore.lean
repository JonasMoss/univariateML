module

public import Asymptotics.Families.FKMLContactTripleInfo
public import Asymptotics.Families.FKMLContactRegularLocScaleInfo
import all Asymptotics.Families.FKMLContactGapTrialBound
import Mathlib.Tactic

set_option linter.style.header false

/-! # Score stability after profiling FKML location

Issue #142. The lower contact may have tied observations. The score
bounds include zero fitted probability and allow shape minus one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

variable {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2))

include ht in
theorem anchored_shift :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ico (0:ℝ) 1, ∀ m ∈ Icc (0:ℝ) 1,
      gap 1 t u = gap 1 t p - m → u ≤ p →
      |anchoredScore t u - anchoredScore t p| ≤ m*W p := by
  obtain ⟨H,hH,hI,hb⟩ := anchored_envelope ht
  refine ⟨fun p ↦ |H p|,by fun_prop,hI.abs,?_⟩
  intro p hp u hu m hm he hup
  rcases hup.eq_or_lt with h|h
  · rw [h,sub_self,abs_zero]
    exact mul_nonneg hm.1 (abs_nonneg _)
  obtain ⟨z,hz,hz'⟩ := anchored_mvt t hu.1 hp.2 h
  have hz0 : z ∈ Ioo (0:ℝ) 1 := ⟨hu.1.trans_lt hz.1,hz.2.trans hp.2⟩
  have hzp := contact_gap_pos ht hz0
  have hzu : gap 1 t u ≤ gap 1 t z := by
    rcases hu.1.eq_or_lt with h0|h0
    · rw [← h0,contact_gap_zero]; exact hzp.le
    exact (gap_strictMonoOn one_pos t ⟨h0,hu.2⟩ hz0 hz.1).le
  have hB := hb p hp z hz0 (by linarith [hz.2,hp.2]) (by linarith [hm.2])
  rw [abs_sub_comm,hz',he,sub_sub_cancel,abs_mul,abs_of_nonneg hm.1]
  exact mul_le_mul_of_nonneg_left ((le_mul_of_one_le_left (abs_nonneg _)
    (le_add_of_nonneg_right (contact_gap_pos ht hp).le)).trans (hB.trans (le_abs_self _))) hm.1

include ht in
theorem score_envelope :
    ∃ S : ℝ → ℝ, Measurable S ∧ MemLp S 2 unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ico (0:ℝ) 1, u ≤ p →
      |anchoredScore t u| ≤ S p ∧ |scaleScore 1 t u| ≤ S p := by
  let a := max t 0
  have ha : a < 1/2 := max_lt ht.2 (by norm_num)
  let S := fun p : ℝ ↦ 1 + |anchoredScore t p| + (1-t)*(1-p)^(-a)
  have hA := anchored_measurable t
  refine ⟨S,by unfold S; fun_prop,?_,?_⟩
  · exact ((memLp_const (1:ℝ)).add (anchored_memLp ht).abs).add
      (((power_memLp ha).comp_measurePreserving reflection).const_mul (1-t))
  intro p hp u hu hup
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hx := sub_pos.mpr hp.2
  have hy := sub_pos.mpr hu.2
  have ht0 := sub_pos.mpr ht'.2
  have hm := (anchored_mono ht').monotoneOn
  have h₁ := hm (show (0:ℝ) ∈ Ico (0:ℝ) 1 from ⟨le_rfl,one_pos⟩) hu hu.1
  rw [show anchoredScore t 0 = -1 by simp [anchoredScore_eq,tail]] at h₁
  have h₂ := hm hu ⟨hp.1.le,hp.2⟩ hup
  have hb : |anchoredScore t u| ≤ 1 + |anchoredScore t p| := by
    rw [abs_le]
    constructor <;> linarith [abs_nonneg (anchoredScore t p),le_abs_self (anchoredScore t p)]
  have hc : |locationScore 1 t u| ≤ (1-t)*(1-p)^(-a) := by
    rw [locationScore,show contribution 1 t u = 0 by simp [contribution],sub_zero]
    have hv : |contribution t 1 (1-u)| ≤ (1-t)*(1-u)^(-t) := by
      rcases hu.1.eq_or_lt with hz|hz
      · rw [← hz,sub_zero,contribution]
        simp only [one_rpow,sub_self,rpow_zero,mul_one]
        rw [abs_of_pos (by positivity)]
        linarith
      exact contribution_bound ht'.2 ⟨hy,sub_lt_self _ hz⟩
    apply hv.trans
    apply mul_le_mul_of_nonneg_left _ ht0.le
    exact (rpow_le_rpow_of_exponent_ge hy (sub_le_self _ hu.1) (neg_le_neg (le_max_left _ _))).trans
      (rpow_le_rpow_of_nonpos hx (sub_le_sub_left hup 1) (neg_nonpos.mpr (le_max_right _ _)))
  refine ⟨hb.trans (le_add_of_nonneg_right (by positivity)),?_⟩
  have he : scaleScore 1 t u = anchoredScore t u - locationScore 1 t u := by
    simp [anchoredScore]
  rw [he]
  exact (abs_sub _ _).trans (add_le_add hb hc)

end Asymptotics.FKMLContact.Triple
