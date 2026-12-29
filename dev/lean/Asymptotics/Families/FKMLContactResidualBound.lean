module

public import Asymptotics.Families.FKMLContactResidual
public import Asymptotics.Families.FKMLContactGapScaleBound
import all Asymptotics.Families.FKMLTransitionBalance
import all Asymptotics.Families.FKMLTransitionPair
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # From observation bounds to the fast FKML pole equation

Issue #142. A small change in the leading coefficient costs an inverse
gap. Its singular part is absorbed by the change of the pole itself.
-/

public section
noncomputable section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLTransition
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {t p H m k C : ℝ}

theorem contact_inverse_cost (ht : t ∈ Ico (1/2:ℝ) 1) (hC : 0 < C)
    (hm : 0 ≤ m) (hsmall : C*(|H|+m) ≤ k*(1/t-1)) :
    C*(|H|+m)*(gap t 1 p+H)⁻¹ ≤
      k*|poleTerm t 1 p H-basePole t 1 p| + (|H|+m)*(C*(gap t 1 p)⁻¹) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  have he : poleTerm t 1 p H-basePole t 1 p =
      (1/t-1)*((gap t 1 p+H)⁻¹-(gap t 1 p)⁻¹) := by
    rw [basePole,poleTerm,poleTerm,add_zero]
    ring
  rw [he,abs_mul,abs_of_pos ha]
  have hb := mul_le_mul_of_nonneg_right hsmall (abs_nonneg ((gap t 1 p+H)⁻¹-(gap t 1 p)⁻¹))
  have hd := mul_le_mul_of_nonneg_left (le_abs_self ((gap t 1 p+H)⁻¹-(gap t 1 p)⁻¹))
    (show 0 ≤ C*(|H|+m) by positivity)
  linarith only [hb,hd]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t 1)) {n : ℕ} {w : Ω}

theorem contact_score_sum (ht : t ∈ Ico (1/2:ℝ) 1) (hn : 0 < n)
    {E : ℕ → ℝ} {W F : ℝ → ℝ}
    (hg : ∀ i, g.obs i w = gap t 1 (s.obs i w))
    (hi : Interior t 1 (fun i ↦ s.obs i w) n H)
    (hz : ∑ i ∈ Finset.range n, E i = 0)
    (he : ∀ i < n, let p := s.obs i w
      |E i - (poleTerm t 1 p H + F p)| ≤
        k*|poleTerm t 1 p H-basePole t 1 p| + (|H|+m)*W p) :
    let z := (n:ℝ)^t*H
    |residualAt g n w z + scaledSum s F t n w| ≤
      k*|residualAt g n w z - residualAt g n w 0| +
        (|H|+m)*n/(n:ℝ)^t*empiricalMean s W n w := by
  have h := (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum fun i h ↦ he i (Finset.mem_range.mp h))
  have hc := sum_change ht hi
  unfold change at hc
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,hz,
    zero_sub,abs_neg,hc] at h
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hn' := rpow_pos_of_pos hn0 t
  dsimp only
  unfold residualAt scaledSum empiricalMean
  rw [score_identity g hn w _ hg,score_identity g hn w 0 hg,zero_div,
    mul_div_cancel_left₀ _ hn'.ne',← add_div,← sub_div,abs_div,abs_div,abs_of_pos hn',
    ← mul_div_assoc,div_mul_eq_mul_div,← add_div]
  apply div_le_div_of_nonneg_right _ hn'.le
  apply h.trans
  unfold total
  simp only [smul_eq_mul]
  apply le_of_eq
  field_simp

end Asymptotics.FKMLContact
