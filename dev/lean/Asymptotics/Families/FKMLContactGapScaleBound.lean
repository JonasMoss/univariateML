module

public import Asymptotics.Families.FKMLContactGapScaleNoise
public import Asymptotics.Families.FKMLTransitionBalance
import all Asymptotics.Families.FKMLTransitionBalance
import all Asymptotics.Families.FKMLTransitionPair
import all Asymptotics.Edge.General
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fractional scale residual at a fitted FKML contact

Issue #142. The inverse-gap increments from the common endpoint shift
have one sign across the sample. Changing scale adds an error controlled
by the empirical mean of the inverse gap.
-/

public section
noncomputable section
open Set MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLTransition
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t : ℝ} (g : IIDSample P (gapLaw t 1))
  {n : ℕ} {w : Ω} {H m σ k C p u : ℝ} {v : ℕ → ℝ}

private theorem fit_range (ht : t ∈ Ioo (1/2:ℝ) 1) (hu : u ∈ Ioc (0:ℝ) 1) :
    gap t 1 u ∈ Ioc (0:ℝ) 2 := by
  rcases hu.2.eq_or_lt with he|he
  · subst u
    have h : gap t 1 1 = 1+t := by simp [gap,FKMLWindows.opposite]
    rw [h]
    exact ⟨by linarith [ht.1],by linarith [ht.2]⟩
  have h := gap_inside (show 0<t by linarith [ht.1]) one_pos ⟨hu.1,he⟩
  exact ⟨h.1,by linarith [h.2,ht.2]⟩

theorem scale_feasible (ht : t ∈ Ioo (1/2:ℝ) 1) (hn : 0 < n) (hs : 0 < σ)
    (hg : ∀ i, g.obs i w = gap t 1 (s.obs i w))
    (hv : ∀ i < n, v i ∈ Ioc (0:ℝ) 1 ∧ gap t 1 (s.obs i w)+H = σ*gap t 1 (v i)) :
    (n:ℝ)^t*H ∈ FKMLJoint.region t 1 g n w := by
  intro i hi
  simp only [rate,hg,← mul_add,(hv i hi).2]
  exact mul_pos (by positivity) (mul_pos hs (fit_range ht (hv i hi).1).1)

private theorem pole_algebra {D X Y δ : ℝ} (hk : k ∈ Ioc (0:ℝ) (1/2))
    (hs : 0 < σ) (hsmall : |σ-1| ≤ k/2) (hδ : |σ-1| ≤ δ)
    (hd : |D| ≤ 3*C*δ + k * |σ*X+(σ-1)*Y|) :
    |D+(σ-1)*(X+Y)| ≤ 2*k*|X| + δ*(3*C+2*|Y|) := by
  have hs' : σ ≤ 3/2 := by linarith [(abs_le.mp hsmall).2,hk.2]
  have hx := mul_le_mul_of_nonneg_right hsmall (abs_nonneg X)
  have hy := mul_le_mul_of_nonneg_right hδ (abs_nonneg Y)
  have ha := abs_add_le (σ*X) ((σ-1)*Y)
  rw [abs_mul,abs_of_pos hs,abs_mul] at ha
  have hb := mul_le_mul_of_nonneg_left (abs_add_le X Y) (abs_nonneg (σ-1))
  have hc := mul_le_mul_of_nonneg_left
    (ha.trans (add_le_add (mul_le_mul_of_nonneg_right hs' (abs_nonneg X)) hy)) hk.1.le
  apply (abs_add_le _ _).trans
  rw [abs_mul]
  linarith [mul_le_mul_of_nonneg_right (show k ≤ 1 by linarith [hk.2])
    (mul_nonneg ((abs_nonneg _).trans hδ) (abs_nonneg Y))]

private theorem scale_point (ht : t ∈ Ioo (1/2:ℝ) 1)
    (hk : k ∈ Ioc (0:ℝ) (1/2)) (hC : 0 ≤ C) (hm : 0 ≤ m) (hs : 0 < σ)
    (hsmall : |σ-1| ≤ k/2) (hH : H = t*m+(1+t)*(σ-1))
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : u ∈ Ioc (0:ℝ) 1)
    (he : gap t 1 p+H = σ*gap t 1 u)
    (hb : |(anchoredScore t (1-u)/(1+t)-anchoredScore t (1-p)/(1+t))-
      (basePole t 1 u-basePole t 1 p)| ≤ C*|gap t 1 u-gap t 1 p| + k*|basePole t 1 u-basePole t 1 p|) :
    |anchoredScore t (1-u)/(1+t) - (poleTerm t 1 p H +
      (anchoredScore t (1-p)/(1+t) - basePole t 1 p))| ≤
      2*k*|change t 1 p H| + (3*C+2)*(|H|+m)*(1+(gap t 1 p)⁻¹) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hδ : |σ-1| ≤ |H|+m := by
    have h : (1+t)*(σ-1) = H-t*m := by linarith
    have h₁ := abs_sub H (t*m)
    rw [← h,abs_mul,abs_of_pos (show 0 < 1+t by positivity),abs_mul,abs_of_pos ht0,
      abs_of_nonneg hm] at h₁
    nlinarith [mul_le_of_le_one_left hm ht.2.le,mul_nonneg ht0.le (abs_nonneg (σ-1))]
  have hmove : |gap t 1 u-gap t 1 p| ≤ 3*(|H|+m) := by
    have h := fit_range ht hu
    rw [show gap t 1 u-gap t 1 p = H-(σ-1)*gap t 1 u by linarith]
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_pos h.1]
    linarith [mul_le_mul hδ h.2 h.1.le (by positivity)]
  let X := change t 1 p H
  let Y := raw t 1 p
  have hraw : basePole t 1 u-basePole t 1 p = σ*X+(σ-1)*Y := by
    have heq : basePole t 1 u-basePole t 1 p = raw t 1 u - raw t 1 p := by
      simp only [basePole,poleTerm,raw,add_zero]; ring
    rw [heq,raw_fit hs he]
    unfold X Y change
    ring
  have hy : |Y| ≤ (gap t 1 p)⁻¹ := by
    have h := (fit_range ht ⟨hp.1,hp.2.le⟩).1
    have h₀ : 0 ≤ 1/t-1 := sub_nonneg.mpr ((le_div_iff₀ ht0).mpr (by linarith [ht.2]))
    have h₁ : 1/t ≤ 2 := (div_le_iff₀ ht0).mpr (by linarith [ht.1])
    rw [show Y = (1/t-1)*(gap t 1 p)⁻¹ from rfl,abs_of_nonneg (by positivity)]
    exact mul_le_of_le_one_left (by positivity) (by linarith)
  let D := (anchoredScore t (1-u)/(1+t)-anchoredScore t (1-p)/(1+t)) -
    (basePole t 1 u-basePole t 1 p)
  have hD : |D| ≤ 3*C*(|H|+m)+k*|σ*X+(σ-1)*Y| := by
    apply hb.trans
    rw [hraw]
    exact add_le_add_left ((mul_le_mul_of_nonneg_left hmove hC).trans_eq (by ring)) _
  apply le_trans _ ((pole_algebra hk hs hsmall hδ hD).trans ?_)
  · apply le_of_eq
    congr 1
    unfold D
    rw [hraw]
    unfold X change
    ring
  apply add_le_add_right
  rw [mul_comm (3*C+2),mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  nlinarith [(abs_nonneg Y).trans hy]

theorem scale_bound (ht : t ∈ Ioo (1/2:ℝ) 1) (hn : 0 < n)
    (hk : k ∈ Ioc (0:ℝ) (1/2)) (hC : 0 ≤ C) (hm : 0 ≤ m) (hs : 0 < σ)
    (hsmall : |σ-1| ≤ k/2) (hH : H = t*m+(1+t)*(σ-1))
    (hg : ∀ i, g.obs i w = gap t 1 (s.obs i w))
    (hp : ∀ i < n, s.obs i w ∈ Ioo (0:ℝ) 1)
    (hv : ∀ i < n, v i ∈ Ioc (0:ℝ) 1 ∧ gap t 1 (s.obs i w)+H = σ*gap t 1 (v i))
    (hz : ∑ i ∈ Finset.range n, anchoredScore t (1-v i)/(1+t) = 0)
    (hb : ∀ p ∈ Ioc (0:ℝ) 1, ∀ u ∈ Ioc (0:ℝ) 1,
      |(anchoredScore t (1-u)/(1+t)-anchoredScore t (1-p)/(1+t))-
      (basePole t 1 u-basePole t 1 p)| ≤ C*|gap t 1 u-gap t 1 p| + k*|basePole t 1 u-basePole t 1 p|) :
    let z := (n:ℝ)^t*H
    |residualAt g n w z + scaledSum s (fun p ↦ anchoredScore t (1-p)/(1+t)-basePole t 1 p) t n w| ≤
      2*k*|residualAt g n w z - residualAt g n w 0| +
        (3*C+2)*(|H|+m)*n/(n:ℝ)^t*(1+empiricalMean s (fun p ↦ (gap t 1 p)⁻¹) n w) := by
  have ha : Interior t 1 (fun i ↦ s.obs i w) n H := by
    intro i hi
    exact ⟨(fit_range ht ⟨(hp i hi).1,(hp i hi).2.le⟩).1,
      lt_of_lt_of_eq (mul_pos hs (fit_range ht (hv i hi).1).1) (hv i hi).2.symm⟩
  have hest (i) (hil : i ∈ Finset.range n) := by
    have hi := Finset.mem_range.mp hil
    exact scale_point ht hk hC hm hs hsmall hH (hp i hi) (hv i hi).1 (hv i hi).2
      (hb _ ⟨(hp i hi).1,(hp i hi).2.le⟩ _ (hv i hi).1)
  have h := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hest)
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,hz,
    zero_sub,abs_neg,sum_change ⟨ht.1.le,ht.2⟩ ha,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul,mul_one] at h
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hn' := rpow_pos_of_pos hn0 t
  dsimp only
  unfold residualAt scaledSum empiricalMean
  rw [score_identity g hn w _ hg,score_identity g hn w 0 hg,zero_div,
    mul_div_cancel_left₀ _ hn'.ne',← add_div,← sub_div,abs_div,abs_div,abs_of_pos hn',
    ← mul_div_assoc,div_mul_eq_mul_div,← add_div]
  apply div_le_div_of_nonneg_right _ hn'.le
  simp only [Finset.sum_sub_distrib]
  apply h.trans
  unfold total
  simp only [smul_eq_mul]
  apply le_of_eq
  field_simp

end Asymptotics.FKMLContact
