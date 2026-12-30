module

public import Asymptotics.Families.FKMLContactClearanceMean
public import Asymptotics.Families.FKMLContactGapBothFit
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounds for the smooth FKML scores at a moving endpoint

The upper tail is bounded after multiplication by the opposite power
for negative shape. At zero we use the observed log gap. For positive
shape the fitted support must retain a fraction of the true right gap.

## Deviations
These are deterministic bounds. The stochastic hypotheses on the
observed right gaps are discharged separately.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {q : Chart} {p v a b : ℝ}

private theorem left_tail (ha : a ∈ Icc (1/2:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) :
    0 ≤ tail a v ∧ tail a v ≤ 2*(1-v) := by
  have ha₀ : 0 < a := by linarith [ha.1]
  refine ⟨(tail_mvt _ hv ha.2).1,?_⟩
  rw [tail,ite_eq_right ha₀.ne',div_le_iff₀ ha₀]
  have h := rpow_le_rpow_of_exponent_ge hv.1 hv.2.le ha.2
  rw [rpow_one] at h
  nlinarith [ha.1,hv.2]

private theorem general_bound (l : Bool) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hb : b ∈ Ico (-1:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) :
    |smooth l a b v| ≤ 1+2*((2+tail b (1-v))*(1-v)^(-b)) := by
  have hw : 1-v ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hv.2,sub_lt_self _ hv.1⟩
  have hr := (tail_mvt _ hw hb.2.le).1
  have hl := left_tail ha hv
  have hm : |multiplier l a b v| ≤ 2+tail b (1-v) := by
    cases l <;> simp [multiplier,quantile,abs_le] <;> (try constructor) <;>
      linarith [hl.1,hl.2,hv.1]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul]
  apply add_le_add (by split <;> norm_num)
  calc
    _ ≤ (2+tail b (1-v)) * ((1-b)*(1-v)^(-b)) :=
      mul_le_mul hm (contribution_bound hb.2 hw) (abs_nonneg _) (by positivity)
    _ ≤ (2+tail b (1-v)) * (2*(1-v)^(-b)) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right (by linarith [hb.1])
        (rpow_pos_of_pos hw.1 _).le) (by positivity)
    _ = _ := by ring

theorem neg_bound (l : Bool) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hb : b ∈ Ico (-1:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) (ht : t < 0) (hh : b ≤ t/2) :
    |smooth l a b v| ≤ 5+2*(2/(-t)) := by
  have hb₀ : b < 0 := by linarith
  have hw := sub_pos.mpr hv.2
  have hu := rpow_le_one hw.le (sub_le_self 1 hv.1.le) (neg_nonneg.mpr hb₀.le)
  have hi : tail b (1-v)*(1-v)^(-b) ≤ 2/(-t) := by
    calc
      _ = (1-(1-v)^(-b))/(-b) := by
        rw [tail,ite_eq_right hb₀.ne,rpow_neg hw.le]
        field_simp
        ring
      _ ≤ 1/(-b) := by
        exact div_le_div_of_nonneg_right (sub_le_self _ (rpow_pos_of_pos hw _).le) (by linarith)
      _ ≤ _ := by rw [div_le_div_iff₀ (by linarith) (by linarith)]; linarith
  refine (general_bound l ha hb hv).trans ?_
  linarith

theorem zero_bound (l : Bool) (ha : q.2.1 ∈ Icc (1/2:ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hμ : 0 ≤ q.1.1) (hs : 1/2 ≤ q.1.2)
    (hy : physical q v = gap 1 0 p) (hh : |q.2.2| * (4+2*|log (1-p)|) ≤ 1/2) :
    |smooth l q.2.1 q.2.2 v| ≤ 25+8*|log (1-p)| := by
  have hr := (tail_mvt _ (show 1-v ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hv.2,sub_lt_self _ hv.1⟩) hb.2.le).1
  have hl := left_tail ha hv
  simp only [physical,gap,rpow_one,one_mul,FKMLWindows.opposite,↓reduceIte] at hy
  have hj : tail q.2.2 (1-v) ≤ 4+2*|log (1-p)| := by
    have hd : tail q.2.2 (1-v)-tail q.2.1 v ≤ 2+2*|log (1-p)| := by
      by_contra! hn
      have h₀ := mul_le_mul_of_nonneg_right hs (show 0 ≤ tail q.2.2 (1-v)-tail q.2.1 v by
        linarith [abs_nonneg (log (1-p))])
      linarith [neg_le_abs (log (1-p)),hp.2]
    linarith [hl.2,hv.1]
  have hi : q.2.2*tail q.2.2 (1-v) ≤ 1/2 :=
    (mul_le_mul (le_abs_self _) hj hr (abs_nonneg _)).trans hh
  have hk : (1-v)^(-q.2.2) ≤ 2 := by
    rw [rpow_neg (sub_pos.mpr hv.2).le,inv_le_comm₀ (rpow_pos_of_pos (sub_pos.mpr hv.2) _) (by norm_num)]
    by_cases h : q.2.2 = 0
    · norm_num [h]
    rw [tail,ite_eq_right h,mul_div_cancel₀ _ h] at hi
    linarith
  refine (general_bound l ha hb hv).trans ?_
  nlinarith

theorem pos_bound (l : Bool) (ha : q.2.1 ∈ Icc (1/2:ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (ht : 0 < t) (hb' : t/2 ≤ q.2.2)
    (hs : q.1.2 ∈ Ioc (0:ℝ) 2) (hy : physical q v = gap 1 t p)
    {d : ℝ} (hd : 0 < d) (hh : d*gap t 1 (1-p) ≤ gap t 1 (1-p)+bothShift t q) :
    |smooth l q.2.1 q.2.2 v| ≤ 1+2*((2+2/t)*(12/d))*(1-p)^(-t) := by
  have hb₀ : 0 < q.2.2 := by linarith
  have hw := sub_pos.mpr hv.2
  have hp₀ := sub_pos.mpr hp.2
  have hs₀ := hs.1
  have hk := rpow_pos_of_pos hw q.2.2
  have hi : gap t 1 (1-p)+bothShift t q =
      t*q.1.2/q.2.2*((1-v)^q.2.2+q.2.2*tail q.2.1 v) := by
    simp only [physical,gap,FKMLWindows.opposite,tail,hb₀.ne',ht.ne',↓reduceIte,
      rpow_one,one_mul] at hy
    rw [gap,FKMLWindows.opposite,ite_eq_right one_ne_zero,rpow_one,bothShift]
    unfold tail
    rw [show q.1.1 = _ from eq_sub_of_add_eq hy]
    field_simp
    ring
  have hj : 1-v ≤ (1-v)^q.2.2 :=
    (rpow_one _).symm.trans_le (rpow_le_rpow_of_exponent_ge hw
      (sub_le_self _ hv.1.le) hb.2.le)
  have hl := left_tail ha hv
  have hq : t*q.1.2/q.2.2 ≤ 4 := by
    rw [div_le_iff₀ hb₀]
    nlinarith [hs.2]
  have hd' : d*(1-p)^t ≤ 12*(1-v)^q.2.2 := by
    calc
      _ ≤ d*gap t 1 (1-p) := by
        apply mul_le_mul_of_nonneg_left _ hd.le
        simp [gap,FKMLWindows.opposite]
        exact mul_nonneg ht.le hp₀.le
      _ ≤ _ := hh
      _ = _ := hi
      _ ≤ 4*(3*(1-v)^q.2.2) := by
        have h₁ := hl.1
        apply mul_le_mul hq _ (by positivity) (by norm_num)
        linarith [hl.2,mul_le_of_le_one_left hl.1 hb.2.le]
      _ = _ := by ring
  have hm : (1-v)^(-q.2.2) ≤ 12/d * (1-p)^(-t) := by
    rw [rpow_neg hw.le,rpow_neg hp₀.le]
    field_simp
    linarith
  have hn : tail q.2.2 (1-v) ≤ 2/t := by
    rw [tail,ite_eq_right hb₀.ne',div_le_div_iff₀ hb₀ ht]
    nlinarith
  refine (general_bound l ha hb hv).trans ?_
  rw [mul_assoc (2:ℝ) ((2+2/t)*(12/d)),mul_assoc (2+2/t)]
  gcongr

end Clearance
end Asymptotics.FKMLContact
