module

public import Asymptotics.Families.FKMLContactLeadingClearance
public import Asymptotics.Families.FKMLContactProfileUniform
import all Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLContactClearanceEnvelope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One-sided profile bounds for a linked FKML contact

At the minimum the profile derivatives have opposite orientations
under the two physical holds. Their adverse parts are uniformly
bounded even as the fitted probability tends to zero.

## Deviations
The opposite shape is held in [1/2,1). The bounds only concern
the lower half of the fitted probability interval.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {a p : ℝ}

def sign (L : Bool) : ℝ := if L then 1 else -1

private theorem location_bounds (ht : t < 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) :
    locationScore a t p ≤ (1-t)*2 ∧ -(p^(-a)) ≤ locationScore a t p ∧
    (a = 1 → 0 ≤ locationScore a t p) := by
  have hp₀ := hp.1
  have hw : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have h₁ := hw.1
  have hd := sub_nonneg.mpr ha.2
  have ht' := sub_nonneg.mpr ht.le
  have hl : 0 ≤ contribution a t p := by unfold contribution;positivity
  have hr : 0 ≤ contribution t a (1-p) := by
    unfold contribution
    rw [sub_sub_cancel]
    positivity
  unfold locationScore
  refine ⟨?_,?_,?_⟩
  · refine (sub_le_self _ hl).trans ((le_abs_self _).trans ((contribution_bound ht hw).trans ?_))
    have h := rpow_le_rpow_of_exponent_ge hw.1 hw.2.le (show -1 ≤ -t by linarith [ht])
    rw [rpow_neg_one] at h
    apply mul_le_mul_of_nonneg_left (h.trans ?_) ht'
    rw [inv_le_comm₀ hw.1 (by norm_num)]
    linarith
  · rcases ha.2.eq_or_lt with he|he
    · simp only [he,contribution,sub_self,zero_mul,zero_div,sub_zero] at hr ⊢
      exact (neg_nonpos.mpr (rpow_pos_of_pos hp.1 _).le).trans hr
    have h := (le_abs_self _).trans ((contribution_bound he hp (b:=t)).trans
      (mul_le_of_le_one_left (rpow_pos_of_pos hp.1 _).le (by linarith [ha.1])))
    linarith
  intro he
  subst a
  simpa [contribution] using hr

private theorem near_location (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) :
    locationScore a t p ≤ 2 ∧ -(p^(-a)) ≤ locationScore a t p ∧
    (a = 1 → 0 ≤ locationScore a t p) := by
  obtain ⟨h, h'⟩ := location_bounds ht.2 ha hp hu
  exact ⟨by linarith [ht.1], h'⟩

private theorem p_log (ha : a ∈ Icc (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1) :
    -2 ≤ p^a*log p := by
  have hh := Real.log_le_sub_one_of_pos (inv_pos.mpr (rpow_pos_of_pos hp.1 a))
  rw [log_inv,log_rpow hp.1] at hh
  have h := mul_le_mul_of_nonneg_right hh (rpow_pos_of_pos hp.1 a).le
  rw [sub_mul,inv_mul_cancel₀ (rpow_pos_of_pos hp.1 a).ne'] at h
  nlinarith [mul_le_mul_of_nonpos_right ha.1
    (mul_nonpos_of_nonneg_of_nonpos (rpow_pos_of_pos hp.1 a).le (log_neg hp.1 hp.2).le),
      rpow_pos_of_pos hp.1 a]

theorem near_score (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1)
    (ha : a ∈ Icc (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) :
    sign L * profiled L t a p ≤ 12 := by
  have ha₀ : 0 < a := by linarith [ha.1]
  have ht₀ : 0 < t := by linarith [ht.1]
  have hl := (log_neg hp.1 hp.2).le
  have hp₀ := hp.1
  have hw := sub_pos.mpr hp.2
  have hd : 0 ≤ log p * displacement a t p := by
    unfold displacement
    exact mul_nonneg_of_nonpos_of_nonpos hl (by simp; positivity)
  have hx := mul_nonpos_of_nonneg_of_nonpos (rpow_pos_of_pos hp.1 a).le hl
  obtain ⟨hk,hk',_⟩ := near_location ht ha hp hu
  cases L
  · have hr := Clearance.left_tail (a:=t) ⟨ht.1,ht.2.le⟩
      (show 1-p ∈ Ioo (0:ℝ) 1 from ⟨hw,sub_lt_self _ hp.1⟩)
    rw [sub_sub_cancel] at hr
    have h₀ : -2 ≤ tail t (1-p)*locationScore a t p := by
      have h := mul_le_mul_of_nonneg_right (hr.2.trans (mul_le_mul_of_nonneg_left
        (self_le_rpow_of_le_one hp.1.le hp.2.le ha.2) (by norm_num))) (rpow_pos_of_pos hp.1 (-a)).le
      rw [mul_assoc,rpow_neg hp.1.le,mul_inv_cancel₀ (rpow_pos_of_pos hp.1 _).ne'] at h
      rw [rpow_neg hp.1.le] at hk'
      linarith [mul_le_mul_of_nonneg_left hk' hr.1]
    have h₁ := mul_le_mul_of_nonpos_left hk hx
    have h₂ := mul_nonneg (by positivity : 0 ≤ a*p^(a-1)) hd
    rw [sign,ite_eq_right (by decide),profiled_false ha₀ hp]
    linarith [p_log ha hp]
  have h₁ : p^a*(1-a*log p) ≤ 3 := by
    have hx' := mul_le_mul_of_nonpos_right ha.2 hx
    linarith [p_log ha hp,rpow_le_one hp.1.le hp.2.le ha₀.le]
  have h₂ := mul_le_mul_of_nonneg_left hk (show 0 ≤ p^a*(1-a*log p) from
    mul_nonneg (by positivity) (by linarith [mul_nonpos_of_nonneg_of_nonpos ha₀.le hl]))
  rw [sign,ite_eq_left rfl,one_mul,profiled_true ha₀ hp,div_le_iff₀ ht₀]
  linarith [ht.1,mul_nonneg (by positivity : 0 ≤ a^2*p^(a-1)) hd]

private theorem true_lower (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) :
    -10*(1+|log p|) ≤ sign L * profiled L t 1 p := by
  have ha : (1:ℝ) ∈ Icc (1/2:ℝ) 1 := by constructor <;> norm_num
  have hs := left_score_upper ha (show t ∈ Icc (-1:ℝ) 1 from
    ⟨by linarith [ht.1],ht.2.le⟩) hp
  obtain ⟨hl,_,hl₀⟩ := near_location ht ha hp hu
  have hl' := hl₀ rfl
  cases L
  · have hh := Clearance.left_tail (a:=t) ⟨ht.1,ht.2.le⟩
      (show 1-p ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
    have hq : quantile 1 t p ≤ 2 := by
      unfold quantile
      linarith [hh.2,(Clearance.left_tail ha hp).1,hp.2]
    simp only [sign,profiled,Bool.false_eq_true,↓reduceIte,scaleScore]
    linarith [mul_le_mul hq hl hl' (by norm_num),abs_nonneg (log p)]
  simp only [sign,profiled,↓reduceIte,one_pow,one_mul]
  rw [le_div_iff₀ (by linarith [ht.1] : 0 < t)]
  linarith [mul_le_mul_of_nonneg_right ht.1 (abs_nonneg (log p)),ht.1]

theorem truth (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (p : ℝ) :
    profiled L t 1 p = basePole t 1 (1-p)+smoothPart L t p := by
  have ht₀ : 0 < t := by linarith [ht.1]
  cases L
  · rw [profiled_false_one ht₀,smoothPart,nuisance,ite_eq_right (by decide)]
    ring
  rw [profiled_true_one ht₀,smoothPart,nuisance,ite_eq_left rfl]
  ring

theorem near_error (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : p ≤ 1/2) {v e : ℝ} (hv : v ∈ Ioo (0:ℝ) 1)
    (hv' : v ≤ 1/2) (he : p ≤ 2*|e|) :
    sign L * profiled L t a v - sign L * profiled L t 1 p ≤
      44*((1+|log p|+|log (1-p)|)^2/p*|e|) := by
  let M := (1+|log p|+|log (1-p)|)^2
  have hh : 1+|log p| ≤ M := by
    unfold M
    nlinarith [abs_nonneg (log p),abs_nonneg (log (1-p))]
  have hm : 0 ≤ M := by unfold M; positivity
  have hw : M ≤ 2*(M/p*|e|) := by
    rw [div_mul_eq_mul_div,← mul_div_assoc,le_div_iff₀ hp.1]
    linarith [mul_le_mul_of_nonneg_left he hm]
  change _ ≤ 44*(M/p*|e|)
  linarith [near_score L ht ha hv hv',true_lower L ht hp hu,abs_nonneg (log p)]

end LinkedFace
end Asymptotics.FKMLContact
