module

public import Asymptotics.Families.FKMLTransitionSample
import all Asymptotics.Families.FKMLJointGainSample
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Relative fixed-shape likelihood bound at both endpoint rates, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Face Asymptotics.Endpoint
open Asymptotics.FKMLJoint Asymptotics.FKMLMixed
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t e : ℝ}

def fixedValue (t : ℝ) (n : ℕ) (w : Ω) (x y : ℝ) :=
  objective t c (rightGaps s c t) n w y + FKMLCritical.gain (leftGaps s c t) n w x

def actualFixed (t : ℝ) (n : ℕ) (w : Ω) (x y : ℝ) :=
  ∑ j ∈ Finset.range n, fixedGain c t (inside (s.obs j w)) (x/criticalRate n) (y/(n:ℝ)^t)

def size (t : ℝ) (n : ℕ) (x y : ℝ) := |x/criticalRate n| + |y/(n:ℝ)^t|

theorem sample_gain (ht : t ∈ Ioo c 1) (he : 0 < e) (he' : e ≤ 1) :
    ∃ K > (0:ℝ), ∀ᶠ i in highProbability P, ∀ x y : ℝ,
      allowed (leftGaps s c t) i.1 i.2 x →
      y ∈ region t c (rightGaps s c t) i.1 i.2 →
      size t i.1 x y ≤ e/16 →
      |actualFixed s t i.1 i.2 x y - fixedValue s t i.1 i.2 x y| ≤
        e*(|x|+|y| + x*reference (leftGaps s c t) i.1 i.2 +
          y*residualAt (rightGaps s c t) i.1 i.2 0 - fixedValue s t i.1 i.2 x y) +
        (size t i.1 x y)^2*(K*i.1) := by
  have hr : t ∈ Range := ⟨ht.1.le,ht.2⟩
  obtain ⟨A,hA,ha⟩ := side_estimate (orientedLeft s) FKMLDouble.half_closed hr he he'
  obtain ⟨B,hB,hb⟩ := side_estimate (orientedRight s) hr FKMLDouble.half_closed he he'
  refine ⟨A+B,by positivity,?_⟩
  filter_upwards [ha,hb,critical_small (orientedLeft s) ht he,
    fractional_small (orientedRight s) ht he,highProbability_atTop P (eventually_gt_atTop 1)]
    with i hi hj hl hr' hn x y hx hy hs
  let n := i.1
  let w := i.2
  let p := fun j ↦ inside (s.obs j w)
  let h := x/criticalRate n
  let k := y/(n:ℝ)^t
  let g := leftGaps s c t
  let u := rightGaps s c t
  have hn0 : 0 < n := by unfold n; omega
  have hc : 0 < criticalRate n := FKMLDouble.rate_pos hn
  have hf : 0 < (n:ℝ)^t := by positivity
  have hx' : criticalRate n*h = x := mul_div_cancel₀ _ hc.ne'
  have hy' : (n:ℝ)^t*k = y := mul_div_cancel₀ _ hf.ne'
  have hh (j) (hj : j < n) : 0 < gap c t (p j)+h := by
    rw [← mul_pos_iff_of_pos_left hc,mul_add,hx']
    exact hx j hj
  have hk (j) (hj : j < n) : 0 < gap t c (1-p j)+k := by
    rw [← mul_pos_iff_of_pos_left hf,mul_add,hy']
    have hyy := hy j hj
    rw [rate] at hyy
    exact hyy
  have ha' := hi h 0 (by rw [abs_zero,add_zero]; exact (le_add_of_nonneg_right
    (abs_nonneg k)).trans hs) hh (fun j _ ↦ by
      rw [add_zero]; exact (gap_inside (pos hr) half_mem.1 (rev (inside_mem _))).1)
  have hb' := hj k h (by rw [add_comm]; exact hs) hk (fun j h' ↦ by
    change 0 < gap c t (1-(1-p j))+h
    rw [sub_sub_cancel]; exact hh j h')
  have hpow : 0 < (n:ℝ)^c := by positivity
  have hfac : factor n * ((n:ℝ)^c*h) = x := by
    rw [factor,rate,← mul_assoc,div_mul_cancel₀ _ hpow.ne',hx']
  have heq : actualFixed s t n w x y - fixedValue s t n w x y =
      Gain.sideError (orientedLeft s) c t n w h 0 + Gain.sideError (orientedRight s) t c n w k h := by
    rw [← gainError_eq s half_mem.1 (pos hr) hn0 hh hk]
    unfold gainError fixedValue objective
    rw [← convert_gain _ hn,hfac,hy',add_comm (FKMLCritical.gain _ _ _ _)]
    rfl
  rw [heq]
  apply (abs_add_le _ _).trans
  apply (add_le_add ha' hb').trans
  have hsc : (∑ j ∈ Finset.range n, basePole c t (p j)) = criticalRate n * reference g n w := by
    simp only [reference,Edge.score,g,leftGaps,p,basePole,poleTerm,add_zero,mul_inv,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
    field_simp
  have hsf : (∑ j ∈ Finset.range n, basePole t c (1-p j)) = (n:ℝ)^t * residualAt u n w 0 := by
    rw [residualAt,score_identity u hn0 w 0 (p:=fun j ↦ 1-p j) (fun _ ↦ rfl),
      zero_div,mul_div_cancel₀ _ hf.ne']
    rfl
  have hcl := centeredGain_sum g hn0 (w:=w) (p:=p) (fun _ ↦ rfl) h
  have hcr := centeredGain_sum u hn0 (w:=w) (p:=fun j ↦ 1-p j) (fun _ ↦ rfl) k
  rw [← convert_gain _ hn,hfac] at hcl
  rw [hy'] at hcr
  have hsm := mul_le_mul_of_nonneg_left hl (abs_nonneg h)
  have hsm' := mul_le_mul_of_nonneg_left hr' (abs_nonneg k)
  have hax : |h| * (e*criticalRate n) = e * |x| := by
    rw [← hx',abs_mul,abs_of_pos hc]; ring
  have hay : |k| * (e*(n:ℝ)^t) = e * |y| := by
    rw [← hy',abs_mul,abs_of_pos hf]; ring
  rw [hax] at hsm
  rw [hay] at hsm'
  have hcost : (|h|+|(0:ℝ)|)^2*(A*n) ≤ (|h|+|k|)^2*(A*n) := by
    rw [abs_zero,add_zero]; gcongr; exact le_add_of_nonneg_right (abs_nonneg _)
  simp only [orientedLeft,orientedRight,fixedValue,objective,size] at hsm hsm' ⊢
  dsimp only [p,g,u,h,k,n,w] at *
  rw [hsc,hsf,hcl,hcr,← mul_assoc (x/_),← mul_assoc (y/_),mul_comm (x/_),mul_comm (y/_),hx',hy']
  linarith only [hsm,hsm',hcost]

end Asymptotics.FKMLTransition
