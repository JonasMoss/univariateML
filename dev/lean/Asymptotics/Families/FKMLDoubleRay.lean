module

public import Asymptotics.Families.FKMLDoubleConcave
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shrinking a feasible fit toward the double-critical truth

## Deviations
Issue #142. Both shapes are held. Along a ray in endpoint coordinates
the weight in inverse scale coordinates is common to all observations.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Asymptotics.FKMLFractional Asymptotics.FKMLJoint
open Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {p h k t : ℝ}

private theorem repr_log (hp : p ∈ Ioo (0:ℝ) 1)
    (hl : 0 < gap c c p+h) (hr : 0 < gap c c (1-p)+k) :
    log (densityAt c c p ((h,k),c,c)) =
      profile (2*(gap c c p+h)/(2+k+h)) + log (4/(2+k+h)) := by
  have hc : 0 < c := by norm_num
  have hw := hl.trans (Gain.support hc hc hl hr)
  norm_num [Gain.span] at hw
  rw [Gain.log_eq hc hc hp hl hr]
  unfold Gain.slice endpointLog profile
  norm_num
  rw [log_div hw.ne' (by norm_num),log_div (by norm_num) hw.ne']
  ring

private theorem ray_gain (hp : p ∈ Ioo (0:ℝ) 1)
    (hl : 0 < gap c c p+h) (hr : 0 < gap c c (1-p)+k)
    (ht : 0 < t) (ht' : t ≤ 1) :
    t*(2+k+h)/(2+t*k+t*h) * fixedGain c c p h k ≤ fixedGain c c p (t*h) (t*k) := by
  have hc : 0 < c := by norm_num
  have hd := gap_inside hc hc hp
  have hy := gap_inside hc hc (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩)
  have hx := Gain.support hc hc hl hr
  norm_num [Gain.span] at hx hd
  have hL : 0 < 2+k+h := by linarith
  have hb := sub_nonneg.mpr ht'
  have hT : 0 < 2+t*k+t*h := by nlinarith [mul_pos ht hL]
  let a := t*(2+k+h)/(2+t*k+t*h)
  let b := (1-t)*2/(2+t*k+t*h)
  have ha : 0 ≤ a := by unfold a; positivity
  have hb' : 0 ≤ b := by unfold b; positivity
  have hab : a+b = 1 := by unfold a b; field_simp; ring
  have hu : 2*(gap c c p+h)/(2+k+h) ∈ Ioo (0:ℝ) 2 :=
    ⟨by positivity,(div_lt_iff₀ hL).mpr (by linarith)⟩
  have hv := profile_concave.2 hu hd ha hb' hab
  have hw := strictConcaveOn_log_Ioi.concaveOn.2
    (show 4/(2+k+h) ∈ Ioi (0:ℝ) from by exact div_pos (by norm_num) hL)
    (show (2:ℝ) ∈ Ioi 0 from by norm_num) ha hb' hab
  simp only [smul_eq_mul] at hv hw
  rw [show a*(2*(gap c c p+h)/(2+k+h))+b*gap c c p =
    2*(gap c c p+t*h)/(2+t*k+t*h) by unfold a b; field_simp; ring] at hv
  rw [show a*(4/(2+k+h))+b*2 = 4/(2+t*k+t*h) by unfold a b; field_simp; ring] at hw
  have hl' : 0 < gap c c p+t*h := by nlinarith [mul_pos ht hl,mul_nonneg hb hd.1.le]
  have hr' : 0 < gap c c (1-p)+t*k := by nlinarith [mul_pos ht hr,mul_nonneg hb hy.1.le]
  have hz := repr_log (h:=0) (k:=0) hp (by simpa using hd.1) (by simpa using hy.1)
  rw [add_zero,add_zero,add_zero,mul_div_cancel_left₀ _ (by norm_num : (2:ℝ) ≠ 0),
    show (4:ℝ)/2 = 2 by norm_num] at hz
  change a * _ ≤ _
  unfold fixedGain truth
  rw [repr_log hp hl hr,repr_log hp hl' hr',hz]
  linarith only [hv,hw,congrArg (fun z ↦ z * (profile (gap c c p)+log 2)) hab]

theorem shrink {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) (f : Free) {n : ℕ} {w : Ω} {e : V}
    (hn : 0 < n) (hp : 0 < criticalRate n) (hf : e ∈ feasibleEnds s f n w)
    (hg : 0 ≤ localGain s n w e) (ht : 0 < t) (ht' : t ≤ 1) :
    0 ≤ localGain s n w (t • e) := by
  let h := e 0 / criticalRate n
  let k := e 1 / criticalRate n
  let p := fun j ↦ inside (s.obs j w)
  have pos {d x : ℝ} (h : 0 < criticalRate n*d+x) : 0 < d+x/criticalRate n := by
    apply pos_of_mul_pos_right _ hp.le
    rwa [mul_add,mul_div_cancel₀ _ hp.ne']
  have hl (j) (hj : j < n) : 0 < gap c c (p j)+h := pos (hf.2.1 j hj)
  have hr (j) (hj : j < n) : 0 < gap c c (1-p j)+k := pos (hf.2.2 j hj)
  have hc : 0 < c := by norm_num
  have hL := (hl 0 hn).trans (Gain.support hc hc (hl 0 hn) (hr 0 hn))
  norm_num [Gain.span] at hL
  have hT : 0 < 2+t*k+t*h := by nlinarith [mul_pos ht hL]
  have ha := mul_nonneg (show 0 ≤ t*(2+k+h)/(2+t*k+t*h) by positivity) hg
  unfold localGain actual at *
  simp only [PiLp.smul_apply,smul_eq_mul,mul_div_assoc]
  rw [Finset.mul_sum] at ha
  exact ha.trans (Finset.sum_le_sum fun j hj ↦ ray_gain (inside_mem (s.obs j w))
    (hl j (Finset.mem_range.mp hj)) (hr j (Finset.mem_range.mp hj)) ht ht')

end Asymptotics.FKMLDouble
