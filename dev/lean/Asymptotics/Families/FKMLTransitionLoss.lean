module

public import Asymptotics.Families.FKMLTransitionCandidate
public import Asymptotics.Families.FKMLDoublePenalty
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fractional likelihood loss away from the fitted pole root

Issue #142. The nearest observation suffices for a lower bound uniform
over the entire feasible half-line.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {t r v z δ B : ℝ} {n : ℕ} {w : Ω}

private theorem tangent_loss {y : ℝ} (hy : 0 < y) (hv : 0 < y+v) (hz : 0 < y+z) :
    ((v-z)/(y+z+|v-z|))^2 / 4 ≤
      (v-z)*(y+z)⁻¹ - (Window.logMark v y - Window.logMark z y) := by
  have h := FKMLDouble.loss_lower hz (show 0 < y+z+(v-z) by linarith)
  rw [FKMLDouble.loss,show 1+(v-z)/(y+z) = (y+v)/(y+z) by field_simp; ring,
    log_div hv.ne' hz.ne',div_eq_mul_inv (v-z) (y+z)] at h
  unfold Window.logMark
  rw [show 1+v/y = (y+v)/y by field_simp,show 1+z/y = (y+z)/y by field_simp,
    log_div hv.ne' hy.ne',log_div hz.ne' hy.ne']
  linarith only [h]

theorem fractional_loss (ht : t ∈ Ioo (1/2:ℝ) 1) (g : IIDSample P (gapLaw t r))
    (hn : 0 < n) (hw : ∀ j < n, 0 < g.obs j w)
    (hz : z ∈ region t r g n w)
    (hs : score (gapLaw t r) (1/t) (scale 1 (1/t) n) n (fun j ↦ g.obs j w) z = 0)
    (hb : (n:ℝ)^t * Threshold.sampleMin g n w + z ≤ B) (hδ : 0 < δ)
    (hv : v ∈ region t r g n w) (hd : δ ≤ |v-z|) :
    (1/t-1) * ((δ/(B+δ))^2/4) ≤ objective t r g n w z - objective t r g n w v := by
  let y := fun j ↦ scale 1 (1/t) n * g.obs j w
  have ha : 0 < scale 1 (1/t) n := by rw [rate]; positivity
  have hmin : ∃ j < n, g.obs j w ≤ Threshold.sampleMin g n w := by
    by_contra! h
    exact lt_irrefl _ ((Threshold.lt_sampleMin_iff g hn w _).mpr h)
  obtain ⟨j,hj,hm⟩ := hmin
  have hlow : y j + z ≤ B := by
    unfold y
    rw [rate]
    exact le_trans (add_le_add_left (mul_le_mul_of_nonneg_left hm (by positivity)) _) hb
  have hy : 0 < y j + z := hz j hj
  have hB := hy.trans_le hlow
  have hterm : (δ/(B+δ))^2/4 ≤ ((v-z)/(y j+z+|v-z|))^2/4 := by
    apply div_le_div_of_nonneg_right _ (by norm_num)
    rw [sq_le_sq,abs_of_pos (by positivity : 0 < δ/(B+δ)),abs_div,
      abs_of_pos (by positivity : 0 < y j+z+|v-z|)]
    rw [div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith only [mul_le_mul_of_nonneg_left hlow hδ.le,mul_le_mul_of_nonneg_left hd hB.le]
  let F := fun i ↦ ((v-z)/(y i+z+|v-z|))^2/4
  have hsum := Finset.sum_le_sum (s := Finset.range n) (fun i hi ↦
    tangent_loss (mul_pos ha (hw i (Finset.mem_range.mp hi)))
      (hv i (Finset.mem_range.mp hi)) (hz i (Finset.mem_range.mp hi)))
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,← Finset.mul_sum] at hsum
  have hl : F j ≤ ∑ i ∈ Finset.range n, F i :=
    Finset.single_le_sum (f := F) (fun i _ ↦ by unfold F; positivity) (Finset.mem_range.mpr hj)
  have h := mul_le_mul_of_nonneg_left ((hterm.trans hl).trans hsum) (sub_nonneg.mpr (exponent ht).1.le)
  unfold objective Window.sampleLog Window.sampleDistance
  unfold Edge.score at hs
  linear_combination h + (v-z)*hs

end Asymptotics.FKMLTransition
