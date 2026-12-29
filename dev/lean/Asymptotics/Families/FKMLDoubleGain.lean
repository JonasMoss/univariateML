module

public import Asymptotics.Families.FKMLDoubleSmooth
import all Asymptotics.Families.FKMLJointGainBound
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Double-critical fixed-shape likelihood expansion

## Deviations
Issue #142. Uniform over strictly feasible shifts with total magnitude
at most one in gap units. There is no lower bound on fitted clearance.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Asymptotics.FKMLFractional Asymptotics.FKMLFractional.Gain
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {p u h k : ℝ}

theorem smooth_eq (hp : p ∈ Ioo (0:ℝ) 1) :
    smoothTerm c c p = residual (gap c c p - 1)/2 + ∫ x, x⁻¹ ∂gapLaw c c := by
  unfold smoothTerm basePole poleTerm
  rw [score_formula hp,add_zero]
  ring

private theorem move {x y L : ℝ} (hx : |x-1| ≤ 1) (hy : |y-1| ≤ 1)
    (hl : L = 2+k+h) (hw : |h|+|k| ≤ 1) (he : y*L = 2*(x+h)) :
    |residual (y-1)/L - residual (x-1)/2| ≤ 32*(|h|+|k|) := by
  let d := |h|+|k|
  have hb : |2-L| ≤ d := by
    rw [hl,show 2-(2+k+h) = -(h+k) by ring,abs_neg]
    exact abs_add_le _ _
  have hL : 1 ≤ L := by linarith [(abs_le.mp (hb.trans hw)).2]
  have hL' : 0 < L := by linarith
  have hd : |y-1-(x-1)| ≤ 4*d := by
    have hx' : |x| ≤ 2 := by rw [abs_le]; constructor <;> linarith [(abs_le.mp hx).1,(abs_le.mp hx).2]
    have ha : |x*(2-L)| ≤ 2*d := by rw [abs_mul]; gcongr
    have ht := abs_add_le (2*h) (x*(2-L))
    rw [show 2*h+x*(2-L) = (y-1-(x-1))*L by linarith,abs_mul,abs_of_pos hL',
      abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)] at ht
    have hh : |h| ≤ d := le_add_of_nonneg_right (abs_nonneg _)
    linarith [le_mul_of_one_le_right (abs_nonneg (y-1-(x-1))) hL]
  have hm : |residual (x-1)*(2-L)| ≤ 5*d := by
    rw [abs_mul]
    exact mul_le_mul (residual_bound hx) hb (abs_nonneg _) (by norm_num)
  have hn := abs_add_le (2*(residual (y-1)-residual (x-1))) (residual (x-1)*(2-L))
  rw [abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)] at hn
  rw [show residual (y-1)/L - residual (x-1)/2 =
      (2*(residual (y-1)-residual (x-1))+residual (x-1)*(2-L))/(2*L) by field_simp; ring,
    abs_div,abs_of_pos (by positivity : 0 < 2*L),div_le_iff₀ (by positivity)]
  change _ ≤ 32*d*(2*L)
  have h0 : 0 ≤ d := by unfold d; positivity
  linarith only [hn,hm,residual_diff hy hx,hd,h0,mul_le_mul_of_nonneg_left hL h0]

private theorem change_bound (hp : p ∈ Ioo (0:ℝ) 1) (hh : 0 < gap c c p+h)
    (hk : 0 < gap c c (1-p)+k) (hw : |h|+|k| ≤ 1) :
    |correction c c p k h| ≤ 32*(|h|+|k|)*|h| := by
  have hc : 0 < c := by norm_num
  have hd (x : ℝ) (hx : x ∈ uIcc 0 h) :
      DifferentiableAt ℝ (correction c c p k) x ∧
      ‖deriv (correction c c p k) x‖ ≤ 32*(|h|+|k|) := by
    obtain ⟨hx0,hx1⟩ := Gain.segment (gap_inside hc hc hp).1 hh hx
    obtain ⟨u,hu,he⟩ := trial hc hc hx0 hk
    have ht := correction_deriv hc hc hp hx0 hk hu he
    refine ⟨ht.differentiableAt,?_⟩
    have hL := hx0.trans (support hc hc hx0 hk)
    have he' := (eq_div_iff hL.ne').mp he
    rw [show 1+c/c = 2 by norm_num] at he'
    have hz := (gap_inside hc hc hu).1
    have hv : 2 / gap c c u / span c c k x = (gap c c p+x)⁻¹ := by
      rw [← div_mul_eq_div_div,he']
      field_simp
    rw [ht.deriv,norm_eq_abs,score_formula hu,add_div,hv,smooth_eq hp]
    unfold poleTerm
    rw [show 1/c-1 = 1 by norm_num,one_mul]
    ring_nf
    have H := move (gap_unit hp) (gap_unit hu) (show span c c k x = 2+k+x by unfold span; ring)
      (by linarith : |x|+|k| ≤ 1) he'
    ring_nf at H
    exact H.trans (by linarith)
  have hm := (convex_uIcc (𝕜 := ℝ) 0 h).norm_image_sub_le_of_norm_deriv_le
    (fun x hx ↦ (hd x hx).1) (fun x hx ↦ (hd x hx).2) left_mem_uIcc right_mem_uIcc
  have hz : correction c c p k 0 = 0 := by simp [correction,centeredGain]
  rwa [hz,sub_zero,sub_zero,norm_eq_abs,norm_eq_abs] at hm

theorem fixed_bound (hp : p ∈ Ioo (0:ℝ) 1) (hh : 0 < gap c c p+h)
    (hk : 0 < gap c c (1-p)+k) (hw : |h|+|k| ≤ 1) :
    |fixedGain c c p h k - (centeredGain c c p h + centeredGain c c (1-p) k) -
      (h*smoothTerm c c p + k*smoothTerm c c (1-p))| ≤ 32*(|h|+|k|)^2 := by
  have hc : 0 < c := by norm_num
  have hp' : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩
  have hz : 0 < gap c c (1-p)+0 := by simpa using (gap_inside hc hc hp').1
  have hx : 0 < gap c c (1-(1-p))+h := by simpa using hh
  have hl := change_bound hp hh hz (by rw [abs_zero]; linarith [abs_nonneg k])
  have hr := change_bound hp' hk hx (by linarith)
  rw [gain_decomposition hc hc hp hh hk,add_assoc,add_sub_cancel_left,add_sub_cancel_left]
  rw [abs_zero] at hl
  apply (abs_add_le _ _).trans ((add_le_add hl hr).trans ?_)
  nlinarith [mul_nonneg (abs_nonneg h) (abs_nonneg k)]

end Asymptotics.FKMLDouble
