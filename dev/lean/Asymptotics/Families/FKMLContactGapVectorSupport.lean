module

public import Asymptotics.Families.FKMLContactGapVectorMax
import all Asymptotics.Families.FKMLContactGapScaleShiftFit
import all Asymptotics.Families.FKMLRegularWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Support of regular FKML trials with free contact shape, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t R : ℝ} {f : Free}

private theorem trial_positive {p y m : ℝ} {z : V} (hp : p ∈ Ioo (0:ℝ) 1)
    (hy : y ∈ Ioc 0 (gap 1 t p)) (ha : admissible t m f z)
    (hR : 0 < R) (hR' : R ≤ 1/2) (hz : ‖z‖ ≤ R) (hg : 2*R*guardSize t (1-p) < 1) :
    0 < density y (shifted t z) := by
  have hz0 : |z 0| ≤ R := (PiLp.norm_apply_le z 0).trans hz
  have hz2 : |z 2| ≤ R := (PiLp.norm_apply_le z 2).trans hz
  have hs := ha.1
  have hq := admissible_domain ha
  have hμ : 1+z 0 ≤ (1+z 0)/(1+z 1) :=
    le_div_iff₀ ha.2.1.1 |>.mpr (mul_le_of_le_one_right hs.le ha.2.1.2)
  have hl : -(2*R) ≤ log (1+z 0) := by
    have hu := log_le_sub_one_of_pos (inv_pos.mpr hs)
    rw [log_inv] at hu
    have hi : (1+z 0)⁻¹ ≤ 1+2*R := by
      rw [inv_le_iff_one_le_mul₀ hs]
      nlinarith [(abs_le.mp hz0).1]
    linarith
  have hr := feasible_end (a:=t) (d:=y - (1+z 0)/(1+z 1)) (m:=R) (t:=z 2)
    (show 1-p ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
    (by have hu := hy.2; rw [contact_gap_eq] at hu; linarith [hp.2,(abs_le.mp hz0).1])
    (by linarith) hl (by linarith [(abs_le.mp hz2).2]) ha.2.2.1.2.le hg (by positivity)
  rw [Real.exp_log hs] at hr
  obtain ⟨v,hv,hve⟩ := interior_witness (x:=y) hq (Or.inr (sub_lt_self _ hy.1)) hr
  rw [← hve,density_on hq hv]
  exact weight_pos hq hv

theorem trial_support (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      ∀ m ∈ Icc 0 (fixedEdge s t n w),
      ∀ u, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
      ∀ z : V, ‖z‖ ≤ R/√(n:ℝ) → admissible t m f z → positive t n u z := by
  have hl := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [fixed_nonneg s ⟨ht.1,by linarith [ht.2]⟩,Regular.scale_guard s ht.2 hR,
    highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hl.eventually (eventually_gt_atTop (2*R)))]
    with i _ hg hn hs
  intro n w m hm u hu z hz ha j hj
  have hn' : 0 < n := hn
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr hn'
  have hs' : 2*R < √(n:ℝ) := hs
  have hs0 := sqrt_pos.mpr hn0
  have hR' : R/√(n:ℝ) ≤ 1/2 := by rw [div_le_iff₀ hs0];linarith
  have hy : m < gap 1 t (s.obs j w) := by
    have ho : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
      simp only [leftGaps,inside,ite_eq_left (hu j hj).1]
    rw [← ho]
    apply lt_of_lt_of_le (hm.2.trans_lt (sub_lt_self _ (margin_mem hn').1))
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  rw [move_step _ ha.1,true_gap one_pos,(hu j hj).2.2.1]
  apply trial_positive (hu j hj).1 ⟨sub_pos.mpr hy,sub_le_self _ hm.1⟩ ha
    (by positivity) hR' hz
  rw [← mul_div_assoc]
  apply (mul_le_mul_of_nonneg_left (le_abs_self _) (by positivity : 0 ≤ 2*R/√(n:ℝ))).trans_lt
  apply (mul_lt_mul_of_pos_left (hg j hj) (by positivity : 0 < 2*R/√(n:ℝ))).trans_eq
  change 2*R/√(n:ℝ) * ((2*R)⁻¹ * √(n:ℝ)) = 1
  field_simp

end Asymptotics.FKMLContact.Vector
