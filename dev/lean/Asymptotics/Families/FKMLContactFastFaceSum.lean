module

public import Asymptotics.Families.FKMLContactFastFacePoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One-sided comparison of FKML shape scores over the sample

Moving from the regularized contact to the fitted contact changes
the directional score by at most a negligible amount from below.
The fitted clearance can be arbitrarily small at the minimum.

## Deviations
The bound needs the inverse spacing sum and a lower bound on
the opposite gaps. It concerns the two fixed-endpoint shape scores.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {n : ℕ} {w : Ω} {a b k R e : ℝ}

def sumSlope (t : ℝ) (n : ℕ) (w : Ω) (a b k R e : ℝ) :=
  let y := fun j ↦ (leftGaps s 1 t).obs j w
  ∑ j ∈ Finset.range n, slopeTerm a b k (y j-e) (R-y j)

def cost (n : ℕ) := 18005000 * (1+log (n:ℝ)) * (n:ℝ)^(2/5:ℝ)

theorem cost_limit :
    Tendsto (fun n : ℕ ↦ (√(n:ℝ))⁻¹ * cost n) atTop (𝓝 0) := by
  have hr := (tendsto_rpow_atTop (by norm_num : (0:ℝ)<1/10)).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hl := (isLittleO_log_rpow_atTop (by norm_num : (0:ℝ)<1/10)).tendsto_div_nhds_zero.comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hh := ((hr.inv_tendsto_atTop).add hl).const_mul 18005000
  rw [add_zero,mul_zero] at hh
  apply hh.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn₀ : 0 < (n:ℝ) := by positivity
  simp only [cost,Pi.inv_apply,Function.comp_apply,Real.sqrt_eq_rpow]
  rw [show (1:ℝ)/2 = 2/5+1/10 by norm_num,rpow_add hn₀]
  field_simp

private theorem log_lower (hn : 0 < n) {x : ℝ} (hx : ((n:ℝ)^2)⁻¹ ≤ x) :
    -2*(1+log (n:ℝ)) ≤ log x := by
  have hn₀ : 0 < (n:ℝ) := by positivity
  have h := Real.log_le_log (by positivity) hx
  rw [log_inv,log_pow] at h
  norm_num at h
  linarith

omit [IsProbabilityMeasure P] in
theorem sum_change (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hk : |k| ≤ 4) {j : ℕ} (hj : Clearance.Separated s n w t j)
    (hR : ∀ i < n, ((n:ℝ)^2)⁻¹ ≤ R-(leftGaps s 1 t).obs i w)
    (hl : R-fixedEdge s t n w ≤ 6) (hl' : 1/2 ≤ R-e) (hm : margin n ≤ 1/16)
    (he : sampleMin (leftGaps s 1 t) n w-e ∈ Ioc 0 (margin n)) :
    sumSlope s t n w a b k R (fixedEdge s t n w) - sumSlope s t n w a b k R e ≤ cost n := by
  let y := fun i ↦ (leftGaps s 1 t).obs i w
  let m := sampleMin (leftGaps s 1 t) n w
  let d := fixedEdge s t n w
  let A := 1+log (n:ℝ)
  have hd : d = m-margin n := rfl
  obtain ⟨hj,hj',hsep,hsum⟩ := hj
  change y j = m at hj'
  have hn : 0 < n := by omega
  have hn₀ : 0 < (n:ℝ) := by positivity
  have hn₁ : 1 ≤ (n:ℝ) := by exact_mod_cast hn
  have hA : 1 ≤ A := le_add_of_nonneg_right (Real.log_nonneg hn₁)
  have hA₀ : 0 < A := by linarith
  have hm' : ((n:ℝ)^2)⁻¹ ≤ margin n := by
    rw [← rpow_natCast,← rpow_neg hn₀.le]
    exact rpow_le_rpow_of_exponent_le hn₁ (by norm_num)
  have hm₀ := (margin_mem hn).1
  have hm₁ : margin n * n ≤ 1 := by
    rw [← le_div_iff₀ hn₀,one_div,← rpow_neg_one]
    exact rpow_le_rpow_of_exponent_le hn₁ (by norm_num)
  change m-e ∈ Ioc 0 (margin n) at he
  change R-d ≤ 6 at hl
  have hlo : 0 < R-y j := lt_of_lt_of_le (by positivity) (hR _ hj)
  have hmin : slopeTerm a b k (y j-d) (R-y j) - slopeTerm a b k (y j-e) (R-y j) ≤ 5000*A := by
    have hxd : y j-d = margin n := by rw [hj',hd];ring
    apply min_change ha hb hk hA (hxd.symm ▸ hm₀) hlo (by linarith)
      (log_lower hn (hxd.symm ▸ hm')) (log_lower hn (hR _ hj))
    · rw [hj'];exact ⟨he.1,he.2.trans hm⟩
    linarith
  let B := 18000000*A*margin n
  have hlocal (i : ℕ) (hi : i ∈ (Finset.range n).erase j) :
      slopeTerm a b k (y i-d) (R-y i) - slopeTerm a b k (y i-e) (R-y i) ≤
        B*(y i-y j)⁻¹ := by
    have hri := hR i (Finset.mem_range.mp (Finset.mem_of_mem_erase hi))
    have hg : 0 < y i-y j := sub_pos.mpr (hsep i hi).1
    have hgi : y i-y j ≤ y i-d := by linarith
    have hge : y i-y j ≤ y i-e := by linarith [he.1]
    exact nonmin_change ha hb hk hA (hg.trans_le hgi) (lt_of_lt_of_le (by positivity) hri)
      (hg.trans_le hge) (by linarith) (by linarith [he.2])
      (log_lower hn ((hsep i hi).2.trans hgi)) (log_lower hn hri)
      (log_lower hn ((hsep i hi).2.trans hge)) hg hgi hge
      (abs_le.mpr ⟨by linarith [he.2],by linarith [he.1]⟩)
  have hrest := Finset.sum_le_sum hlocal
  rw [← Finset.mul_sum] at hrest
  have hB : 0 ≤ B := by unfold B; positivity
  have hmain := hrest.trans (mul_le_mul_of_nonneg_left hsum hB)
  unfold sumSlope
  simp only
  rw [← Finset.sum_sub_distrib,← Finset.add_sum_erase _ _ (Finset.mem_range.mpr hj)]
  refine (add_le_add hmin hmain).trans ?_
  have hz := one_le_rpow hn₁ (by norm_num : (0:ℝ) ≤ 2/5)
  calc
    _ ≤ 5000*A*(n:ℝ)^(2/5:ℝ)+18000000*A*1*(n:ℝ)^(2/5:ℝ) := by
      apply add_le_add (le_mul_of_one_le_right (by positivity) hz)
      unfold B
      rw [← mul_assoc, mul_assoc (18000000*A)]
      gcongr
    _ = _ := by unfold A cost; ring

end FastFace
end Asymptotics.FKMLContact
