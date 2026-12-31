module

public import Asymptotics.Families.FKMLContactRegularFaceControl
import all Asymptotics.Families.FKMLContactLinkedFacePoint
import all Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One-sided scores at the actual sample minimum

For a two-sided feasible path the upper bound suffices. The log
singularity in the inward contact score has a favorable sign.

## Deviations
The inverse rank is assumed at most one half. The claim at a pinned
endpoint is handled separately.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {a p : ℝ}

private theorem tail_near (ht : t ∈ Ico (-1:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) :
    0 ≤ tail t (1-p) ∧ tail t (1-p) ≤ 4*p := by
  have hw : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  obtain ⟨h, h'⟩ := tail_mvt t hw ht.2.le
  rw [sub_sub_cancel] at h'
  refine ⟨h, h'.trans ?_⟩
  rw [mul_comm (4:ℝ)]
  apply mul_le_mul_of_nonneg_left _ hp.1.le
  apply (rpow_le_rpow_of_exponent_ge hw.1 hw.2.le (show -2 ≤ t-1 by linarith [ht.1])).trans
  rw [rpow_neg hw.1.le, rpow_two, inv_le_comm₀ (by have := hw.1; positivity) (by norm_num)]
  nlinarith

theorem opposite_upper (ht : t ∈ Ico (-1:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) : rightScore a t p ≤ 64 := by
  have hw : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have hx := hw.1
  have hy := sub_pos.mpr hw.2
  have hl : |log (1-p)| ≤ 1 := by
    have h := log_le_sub_one_of_pos (inv_pos.mpr hx)
    rw [log_inv] at h
    rw [abs_of_neg (log_neg hx hw.2)]
    linarith [show (1-p)⁻¹ ≤ 2 by rw [inv_le_comm₀ hx (by norm_num)]; linarith]
  have hd : (1-p)^(t-1)*log (1-p)*displacement t a (1-p) ≤ |log (1-p)| := by
    unfold displacement
    rw [mul_neg,← neg_mul,← div_eq_mul_inv,div_le_iff₀ (by positivity)]
    linarith only [mul_le_mul_of_nonneg_left (neg_le_abs (log (1-p)))
      (rpow_pos_of_pos hx (t-1)).le,
      mul_nonneg (abs_nonneg (log (1-p))) (rpow_pos_of_pos hy (a-1)).le]
  have hv : |velocity t (1-p)| ≤ 4*p :=
    (FKMLRegular.velocity_bound hw t).trans
      ((mul_le_of_le_one_left (tail_near ht hp hu).1 hl).trans (tail_near ht hp hu).2)
  obtain ⟨hk,hk',_⟩ := LinkedFace.location_bounds ht.2 ha hp hu
  have hpt := hp.1
  have hb : |locationScore t a (1-p)| ≤ 4*p⁻¹ := by
    have he : locationScore t a (1-p) = -locationScore a t p := by
      simp [locationScore]
    rw [he,abs_neg,abs_le]
    have h₀ : 1 ≤ p⁻¹ := one_le_inv₀ hpt |>.mpr hp.2.le
    have h₁ := rpow_le_rpow_of_exponent_ge hpt hp.2.le (show -1 ≤ -a by linarith [ha.2])
    rw [rpow_neg_one] at h₁
    constructor <;> linarith [ht.1]
  have h₂ : velocity t (1-p) * locationScore t a (1-p) ≤ 16 := by
    apply (le_abs_self _).trans
    rw [abs_mul]
    apply (mul_le_mul hv hb (abs_nonneg _) (by positivity)).trans_eq
    field_simp
    ring
  rw [rightScore,leftScore]
  linarith only [hd,hl,h₂]

def inwardScore (L : Bool) (a t p : ℝ) :=
  (if L then locationScore a t p / a^2 else -(scaleScore a t p / a)) - leftScore a t p

theorem contact_upper (L : Bool) (ht : t ∈ Ico (-1:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) : inwardScore L a t p ≤ 64 := by
  have ha₀ : 0 < a := by linarith [ha.1]
  have hl := (log_neg hp.1 hp.2).le
  have hp₀ := hp.1
  have hw := sub_pos.mpr hp.2
  have hd : 0 ≤ log p * displacement a t p := by
    unfold displacement
    exact mul_nonneg_of_nonpos_of_nonpos hl (by simp; positivity)
  have hx := mul_nonpos_of_nonneg_of_nonpos (rpow_pos_of_pos hp.1 a).le hl
  obtain ⟨hk,hk',_⟩ := LinkedFace.location_bounds ht.2 ha hp hu
  have hk₀ : locationScore a t p ≤ 4 := by linarith [ht.1]
  cases L
  · have hr := tail_near ht hp hu
    have h₀ : -4 ≤ tail t (1-p)*locationScore a t p := by
      have h := mul_le_mul_of_nonneg_right (hr.2.trans (mul_le_mul_of_nonneg_left
        (self_le_rpow_of_le_one hp.1.le hp.2.le ha.2) (by norm_num))) (rpow_pos_of_pos hp.1 (-a)).le
      rw [mul_assoc,rpow_neg hp.1.le,mul_inv_cancel₀ (rpow_pos_of_pos hp.1 _).ne'] at h
      rw [rpow_neg hp.1.le] at hk'
      linarith [mul_le_mul_of_nonneg_left hk' hr.1]
    have h₁ := mul_le_mul_of_nonpos_left hk₀ hx
    have h₂ := mul_nonneg (by positivity : 0 ≤ a*p^(a-1)) hd
    rw [show inwardScore false a t p = -profiled false t a p / a by
          simp only [inwardScore,profiled,Bool.false_eq_true,↓reduceIte]; field_simp; ring,
        profiled_false ha₀ hp,div_le_iff₀ ha₀]
    linarith [LinkedFace.p_log ha hp,ha.1]
  have h₁ : p^a*(1-a*log p) ≤ 3 := by
    have hx' := mul_le_mul_of_nonpos_right ha.2 hx
    linarith [LinkedFace.p_log ha hp,rpow_le_one hp.1.le hp.2.le ha₀.le]
  have h₂ := mul_le_mul_of_nonneg_left hk₀ (show 0 ≤ p^a*(1-a*log p) from
    mul_nonneg (by positivity) (by linarith [mul_nonpos_of_nonneg_of_nonpos ha₀.le hl]))
  rw [inwardScore,ite_eq_left rfl,sub_le_iff_le_add,div_le_iff₀ (by positivity),
    leftScore, FKMLMixed.fast_velocity ha₀ hp]
  have h₃ := mul_nonneg (by positivity : 0 ≤ a^2*p^(a-1)) hd
  field_simp
  nlinarith [ha.1]

end RegularFace
end Asymptotics.FKMLContact
