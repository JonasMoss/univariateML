module

public import Asymptotics.Families.FKMLDoubleLocalization
public import Asymptotics.Families.FKMLCriticalCharge
import all Asymptotics.Edge.CriticalExpansion
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical endpoint losses beyond bounded windows

## Deviations
Issue #142. The loss controls both the quadratic charge near zero and
arbitrarily steep linear growth outside a fixed critical window.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def loss (d h : ℝ) := h/d - log (1+h/d)

theorem loss_lower {d h : ℝ} (hd : 0 < d) (hh : 0 < d+h) :
    (h/(d+|h|))^2 ≤ 4 * loss d h := by
  let x := √(1+h/d)
  have hp : 0 < 1+h/d := by
    simpa [add_div,hd.ne'] using div_pos hh hd
  have hx : 0 < x := sqrt_pos.mpr hp
  have he : x^2 = 1+h/d := sq_sqrt hp.le
  have hl := log_le_sub_one_of_pos hx
  unfold x at hl
  rw [log_sqrt hp.le] at hl
  have hu : (x-1)^2 ≤ loss d h := by
    unfold loss
    change log (1+h/d)/2 ≤ x-1 at hl
    nlinarith only [he,hl]
  have ht : d*x^2 = d+h := by rw [he,mul_add,mul_one,mul_div_cancel₀ _ hd.ne']
  have hb : d*(x+1) ≤ 2*(d+|h|) := by
    nlinarith only [ht,le_abs_self h,abs_nonneg h,mul_nonneg hd.le (sq_nonneg (x-1))]
  have ha : |h/(d+|h|)| ≤ |x-1| *2 := by
    rw [abs_div,abs_of_pos (by positivity : 0 < d+|h|),div_le_iff₀ (by positivity)]
    have h₁ : |h| = |x-1| *(d*(x+1)) := by
      rw [← abs_of_pos (by positivity : 0 < d*(x+1)),← abs_mul]
      congr 1
      linarith only [ht]
    exact h₁.trans_le ((mul_le_mul_of_nonneg_left hb (abs_nonneg _)).trans_eq (by ring))
  have hs := pow_le_pow_left₀ (abs_nonneg _) ha 2
  rw [sq_abs,mul_pow,sq_abs] at hs
  linarith

def penalty (y : IIDSample P (gapLaw c c)) (n : ℕ) (w : Ω) (h : ℝ) :=
  ∑ j ∈ Finset.range n, loss (y.obs j w) h

omit [IsProbabilityMeasure P] in
theorem penalty_quadratic (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw c c))
    (hy : ∀ j w, y.obs j w = gap c c (s.obs j w)) {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ h : ℝ, |h| ≤ δ →
      (∀ j < n, 0 < y.obs j w) → (∀ j < n, 0 < y.obs j w+h) →
      M*n*h^2 ≤ penalty y n w h := by
  obtain ⟨δ,hd,H⟩ := charge_dominates s half_domain (show 0 < 4*M by positivity)
  refine ⟨δ,hd,?_⟩
  filter_upwards [H] with w hw
  filter_upwards [hw] with n hn h hh hp hf
  have ha := hn h 0 hh (by simpa using hd.le)
  simp only [FKMLMixed.charge,sub_zero,abs_zero,add_zero] at ha
  apply le_of_mul_le_mul_left _ (by norm_num : (0:ℝ) < 4)
  rw [penalty,Finset.mul_sum,← mul_assoc,← mul_assoc]
  apply ha.trans
  refine Finset.sum_le_sum fun j hj ↦ ?_
  rw [← hy]
  exact loss_lower (hp j (Finset.mem_range.mp hj)) (hf j (Finset.mem_range.mp hj))

omit [IsProbabilityMeasure P] in
theorem gain_penalty (y : IIDSample P (gapLaw c c)) {n : ℕ} (hn : 1 < n) (w : Ω) (h : ℝ) :
    gain y n w (criticalRate n*h) =
      criticalRate n*h * reference y n w - penalty y n w h := by
  unfold gain FKMLCritical.contrast Edge.Gaussian.logRemainder penalty loss
  simp only [mul_div_mul_left _ _ (rate_pos hn).ne',Finset.sum_sub_distrib]
  ring

theorem linear_loss (y : IIDSample P (gapLaw c c)) {R : ℝ} (hR : 0 < R) :
    ∀ᶠ i in highProbability P, |reference y i.1 i.2| ≤ R →
      ∀ h : ℝ, (∀ j < i.1, 0 < y.obs j i.2+h) →
      gain y i.1 i.2 (criticalRate i.1*h) + 3/4 * penalty y i.1 i.2 h +
        2 * (criticalRate i.1 * |h|) ≤ 16*(R+2)^2 := by
  let D := 16*(R+2)
  have hD : 0 < D := by unfold D; positivity
  filter_upwards [window y half_domain hD (show 0 < D^2/8 by positivity),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hw hn hg h hf
  let A := criticalRate i.1
  let g := reference y i.1 i.2
  let L := contrast A i.1 (fun j ↦ y.obs j i.2) 0
  have ha : 0 < A := rate_pos hn
  have h0 := (hw 0 (by simpa using hD.le)).1
  have hp : ∀ j < i.1, 0 < A * y.obs j i.2 := fun j hj ↦ by simpa using h0 j hj
  have hz : allowed y i.1 i.2 (A*h) := by
    intro j hj
    rw [← mul_add]
    exact mul_pos ha (hf j hj)
  have he (z : ℝ) : gain y i.1 i.2 z = z*g + L z := by simp [gain,FKMLCritical.contrast,L,g,A]
  have hl : L 0 = 0 := by simp [L,FKMLCritical.contrast,Edge.Gaussian.logRemainder]
  have hi : A*h*g ≤ A*|h| * R := by
    refine (le_abs_self _).trans ?_
    rw [abs_mul,abs_mul,abs_of_pos ha]
    exact mul_le_mul_of_nonneg_left hg (by positivity)
  have hb : L (A*h) + D/4 * (A*|h|) ≤ D^2/4 := by
    by_cases hd : D ≤ |A*h-0|
    · have hu : D/4 * |A*h-0| ≤ L 0 - L (A*h) := by
        refine ray_loss (contrast_concave 0 hp) h0 hD ?_ hz hd
        intro z _ hx
        rw [sub_zero] at hx
        have ht := (abs_lt.mp (hw z hx.le).2).2
        rw [he] at ht
        have hs := congrArg (fun t : ℝ ↦ t^2) hx
        simp only [sq_abs] at hs
        unfold g at ht
        linarith only [hl,ht,hs,sq_nonneg D]
      rw [sub_zero,abs_mul,abs_of_pos ha] at hu
      linarith [sq_nonneg D]
    rw [sub_zero] at hd
    have ht := (abs_lt.mp (hw _ (le_of_not_ge hd)).2).2
    rw [he] at ht
    rw [abs_mul,abs_of_pos ha] at hd
    have hs : (A*h)^2 = (A*|h|)^2 := by rw [mul_pow,mul_pow,sq_abs]
    unfold g at ht
    nlinarith only [ht,hs,sq_nonneg (D-2*(A*|h|))]
  have ht := gain_penalty y hn i.2 h
  rw [he] at ht
  rw [he]
  change A*h*g + L (A*h) = A*h*g - _ at ht
  change A*h*g + L (A*h) + _ + 2*(A*|h|) ≤ _
  unfold D at hb
  linarith only [ht,hb,hi]

end Asymptotics.FKMLDouble
