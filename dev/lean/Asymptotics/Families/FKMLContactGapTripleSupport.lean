module

public import Asymptotics.Families.FKMLContactGapTripleFit
public import Asymptotics.Families.FKMLContactGapTrialSupport
import all Asymptotics.Families.FKMLContactGapScaleShiftFit
import all Asymptotics.Families.FKMLRegularWindow
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform support for local trials at a fitted FKML contact, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t R : ℝ}

private theorem trial_positive {p y : ℝ} {z : V} (hp : p ∈ Ioo (0:ℝ) 1)
    (hy : y ∈ Icc 0 (gap 1 t p)) (hb : t+z 1 ∈ Ico (-1:ℝ) 1)
    (hR : 0 < R) (hR' : R ≤ 1/2) (hz : ‖z‖ ≤ R) (hg : 2*R*guardSize t (1-p) < 1) :
    0 < density y (shifted t z) := by
  have hz0 : |z 0| ≤ R := (PiLp.norm_apply_le z 0).trans hz
  have hz1 : |z 1| ≤ R := (PiLp.norm_apply_le z 1).trans hz
  have hs : 0 < 1+z 0 := by linarith [(abs_le.mp hz0).1]
  have hq := shifted_domain hs hb
  rcases hy.1.eq_or_lt with he|he
  · rw [contact_eq hq (Or.inl ⟨rfl,by simp [shifted,← he]⟩)]
    change 0 < (2*(1+z 0))⁻¹
    positivity
  have hl : -(2*R) ≤ log (1+z 0) := by
    have hu := log_le_sub_one_of_pos (inv_pos.mpr hs)
    rw [log_inv] at hu
    have hi : (1+z 0)⁻¹ ≤ 1+2*R := by
      rw [inv_le_iff_one_le_mul₀ hs]
      nlinarith [(abs_le.mp hz0).1]
    linarith
  have hr := feasible_end (a:=t) (d:=y - (1+z 0)) (m:=R) (t:=z 1)
    (show 1-p ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
    (by have hu := hy.2; rw [contact_gap_eq] at hu; linarith [hp.2,(abs_le.mp hz0).1])
    (by linarith) hl (by linarith [(abs_le.mp hz1).2]) hb.2.le hg (by positivity)
  rw [Real.exp_log hs] at hr
  obtain ⟨v,hv,hve⟩ := interior_witness (x:=y) hq
    (Or.inr (by change 1+z 0-y < (1+z 0)/1; linarith)) hr
  rw [← hve,density_on hq hv]
  exact weight_pos hq hv

theorem trial_support (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := sampleMin (leftGaps s 1 t) n w
      (∃ u : ℕ → ℝ, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n) ∧
      ∀ u, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
      ∀ z : V, ‖z‖ ≤ R/√(n:ℝ) → t+z 1 ∈ Ico (-1:ℝ) 1 → 0 < 1+z 0 ∧
      ∀ j < n, 0 < density (physical (trueParam 1 t) (u j)) (move (trueParam 1 t) (step z)) := by
  have hl := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [trial_guard s ht (-1) (le_refl (0:ℝ)),Regular.scale_guard s ht.2 hR,
    highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hl.eventually (eventually_gt_atTop (2*R)))]
    with i htrial hg hn hs
  intro n w m
  have hn' : 0 < n := hn
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr hn'
  have hs' : 2*R < √(n:ℝ) := hs
  have hs0 := sqrt_pos.mpr hn0
  have hR' : R/√(n:ℝ) ≤ 1/2 := by rw [div_le_iff₀ hs0];linarith
  have hm : 0 ≤ m := loc_scale_min_nonneg s ⟨ht.1,by linarith [ht.2]⟩ hn'
  have hy (j) (hj : j < n) : m ≤ gap 1 t (s.obs j w) := by
    have hp : s.obs j w ∈ Ioo (0:ℝ) 1 := (htrial j hj).1
    have ho : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
      simp only [leftGaps,inside,ite_eq_left hp]
    rw [← ho]
    unfold m sampleMin
    rw [dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  constructor
  · have hu (j) (hj : j < n) := shifted_prob_exists t (htrial j hj).1 hm (hy j hj)
    choose! v hv using hu
    exact ⟨v,fun j hj ↦ ⟨(htrial j hj).1,hv j hj⟩⟩
  intro u hu z hz hb
  have hz0 : |z 0| ≤ 1/2 := (PiLp.norm_apply_le z 0).trans (hz.trans hR')
  have hd : 0 < 1+z 0 := by linarith [(abs_le.mp hz0).1]
  refine ⟨hd,?_⟩
  intro j hj
  rw [move_step _ hd,true_gap one_pos,(hu _ hj).2.2.1]
  apply trial_positive (hu _ hj).1 ⟨sub_nonneg.mpr (hy _ hj),sub_le_self _ hm⟩ hb
    (by positivity) hR' hz
  rw [← mul_div_assoc]
  apply (mul_le_mul_of_nonneg_left (le_abs_self _) (by positivity : 0 ≤ 2*R/√(n:ℝ))).trans_lt
  apply (mul_lt_mul_of_pos_left (hg j hj) (by positivity : 0 < 2*R/√(n:ℝ))).trans_eq
  change 2*R/√(n:ℝ) * ((2*R)⁻¹ * √(n:ℝ)) = 1
  field_simp

end Asymptotics.FKMLContact.Triple
