module

public import Asymptotics.Families.FKMLFractionalLaw
public import Asymptotics.Edge.CriticalExpansion
public import Asymptotics.Basic.RelativeArgmax
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global separation for the critical FKML endpoint

At shape one half, the observed centered score is a feasible reference
shift with high probability. A quadratic approximation on a neighborhood
of this random shift gives a linear loss outside it by concavity.

## Deviations
Issue #142. This treats the compensated log-distance component in units
of the true endpoint scale. Transferring the comparison to the fitted
FKML likelihood also requires control of the remaining terms.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.Face
namespace Asymptotics.FKMLCritical

/-- Extrapolate the loss on a sphere to every more distant feasible point. -/
theorem ray_loss {D : Set ℝ} {L : ℝ → ℝ} (hc : ConcaveOn ℝ D L)
    {g δ : ℝ} (hg : g ∈ D) (hδ : 0 < δ)
    (h : ∀ y ∈ D, |y - g| = δ → δ ^ 2 / 4 ≤ L g - L y)
    {z : ℝ} (hz : z ∈ D) (hd : δ ≤ |z - g|) :
    δ / 4 * |z - g| ≤ L g - L z := by
  have hp := hδ.trans_le hd
  let a := δ / |z - g|
  have ha : 0 < a := div_pos hδ hp
  have hb : 0 ≤ 1 - a := sub_nonneg.mpr ((div_le_one hp).mpr hd)
  have hab : a + (1 - a) = 1 := by ring
  have he : a * |z - g| = δ := div_mul_cancel₀ _ hp.ne'
  have hy := hc.1 hz hg ha.le hb hab
  have hi := hc.2 hz hg ha.le hb hab
  simp only [smul_eq_mul] at hy hi
  have hu := h _ hy (by
    rw [show a * z + (1 - a) * g - g = a * (z - g) by ring,
      abs_mul, abs_of_pos ha, he])
  apply le_of_mul_le_mul_left _ ha
  rw [← mul_assoc, mul_comm a, mul_assoc, he]
  linarith

/-- Exact centered log-distance contribution as a function of scaled shift. -/
def contrast (R : ℝ) (n : ℕ) (d : ℕ → ℝ) (g z : ℝ) :=
  z * g + Edge.Gaussian.logRemainder R n d z

theorem contrast_concave {R : ℝ} {n : ℕ} {d : ℕ → ℝ} (g : ℝ)
    (hd : ∀ i < n, 0 < R * d i) :
    ConcaveOn ℝ {v | feasible R n d v} (contrast R n d g) := by
  constructor
  · intro x hx y hy a b ha hb hab i hi
    rw [smul_eq_mul, smul_eq_mul, show R * d i + (a * x + b * y) =
      a * (R * d i + x) + b * (R * d i + y) by linear_combination -(R * d i) * hab]
    rcases ha.eq_or_lt with rfl | ha'
    · simpa [show b = 1 by linarith] using hy i hi
    · exact add_pos_of_pos_of_nonneg (mul_pos ha' (hx i hi)) (mul_nonneg hb (hy i hi).le)
  · intro x hx y hy a b ha hb hab
    let f (v : ℝ) (i : ℕ) := log (1 + v / (R * d i)) - v / (R * d i)
    have hl (i : ℕ) (hi : i ∈ Finset.range n) :
        a * f x i + b * f y i ≤ f (a * x + b * y) i := by
      have hi' := Finset.mem_range.mp hi
      have he (v : ℝ) (hv : 0 < R * d i + v) : 1 + v / (R * d i) ∈ Ioi (0 : ℝ) := by
        rw [add_div' _ _ _ (hd i hi').ne', one_mul]
        exact div_pos hv (hd i hi')
      have h := strictConcaveOn_log_Ioi.concaveOn.2 (he x (hx i hi')) (he y (hy i hi')) ha hb hab
      have heq : a * (1 + x / (R * d i)) + b * (1 + y / (R * d i)) =
          1 + (a * x + b * y) / (R * d i) := by
        rw [add_div, mul_div_assoc, mul_div_assoc]
        linear_combination hab
      simp only [smul_eq_mul, heq] at h
      unfold f
      linear_combination h
    have hs := Finset.sum_le_sum (s := Finset.range n) hl
    rw [Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum] at hs
    simp only [smul_eq_mul, contrast, Edge.Gaussian.logRemainder]
    unfold f at hs
    linear_combination hs

open Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : ℝ} (s : IIDSample P (gapLaw (1 / 2) r))

def reference (n : ℕ) (w : Ω) :=
  score (gapLaw (1 / 2) r) 2 (criticalRate n) n (fun i ↦ s.obs i w) 0

def gain (n : ℕ) (w : Ω) :=
  contrast (criticalRate n) n (fun i ↦ s.obs i w) (reference s n w)

def allowed (n : ℕ) (w : Ω) :=
  feasible (criticalRate n) n (fun i ↦ s.obs i w)

theorem reference_limit (hr : r ∈ Icc (-1) 1) :
    TendstoInDistribution (reference s) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  have h := critical_pole hr s 0
  rw [neg_zero] at h
  exact h

theorem window (hr : r ∈ Icc (-1) 1) {K ε : ℝ} (hK : 0 < K) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ z : ℝ, |z| ≤ K →
      allowed s i.1 i.2 z ∧
      |gain s i.1 i.2 z - (z * reference s i.1 i.2 - z ^ 2 / 2)| < ε := by
  have ht : (1 / 2 : ℝ) ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num
  have h := gap_edge ht hr
  have hp := gap_density ht hr
  norm_num at h hp
  have hw := Edge.Gaussian.critical_log_expansion h hp s hK hε
  simp only [one_mul] at hw
  simp only [gain, contrast, add_sub_sub_cancel]
  rw [highProbability_iff]
  exact hw

/-- Linear separation holds simultaneously over the entire feasible set.
The reference also supplies the limiting optimized gain. -/
theorem global_loss (hr : r ∈ Icc (-1) 1) {δ ε : ℝ} (hδ : 0 < δ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let g := reference s i.1 i.2
      allowed s i.1 i.2 g ∧ |gain s i.1 i.2 g - g ^ 2 / 2| < ε ∧
      ∀ z, allowed s i.1 i.2 z → δ ≤ |z - g| →
        δ / 4 * |z - g| ≤ gain s i.1 i.2 g - gain s i.1 i.2 z := by
  apply highProbability_of_bounded (boundedInProbability_of_limit (reference_limit s hr))
  intro R hR
  filter_upwards [window s hr (show 0 < R + δ by positivity)
    (show 0 < min ε (δ ^ 2 / 8) by positivity)] with i hi hg
  let g := reference s i.1 i.2
  change |g| ≤ R at hg
  have h0 := (hi 0 (by rw [abs_zero]; positivity)).1
  have hd : ∀ j < i.1, 0 < criticalRate i.1 * s.obs j i.2 := by
    intro j hj
    simpa using h0 j hj
  obtain ⟨hf, hu⟩ := hi g (by linarith)
  rw [show g * reference s i.1 i.2 - g ^ 2 / 2 = g ^ 2 / 2 by unfold g; ring] at hu
  refine ⟨hf, (lt_min_iff.mp hu).1, ?_⟩
  intro z hz hz'
  refine ray_loss (contrast_concave g hd) hf hδ ?_ hz hz'
  intro y _ hy
  have hy' : |y| ≤ R + δ := by
    have h := abs_add_le (y - g) g
    rw [sub_add_cancel, hy] at h
    linarith
  have hv := (lt_min_iff.mp (hi y hy').2).2
  have he := congrArg (fun a : ℝ ↦ a ^ 2) hy
  rw [sq_abs] at he
  change δ ^ 2 / 4 ≤ gain s i.1 i.2 g - gain s i.1 i.2 y
  change |gain s i.1 i.2 y - (y * g - y ^ 2 / 2)| < _ at hv
  linarith only [(abs_lt.mp (lt_min_iff.mp hu).2).1, (abs_lt.mp hv).2, he]

/-- Relative comparison suffices, even before tightness of the trial is known. -/
def Competitive (z : ℕ → Ω → ℝ) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
    let g := reference s i.1 i.2
    let x := z i.1 i.2
    allowed s i.1 i.2 x ∧ gain s i.1 i.2 g - gain s i.1 i.2 x ≤ ε * (1 + |x - g|)

theorem competitive_error (hr : r ∈ Icc (-1) 1) {z : ℕ → Ω → ℝ}
    (hz : Competitive s z) :
    TendstoInMeasure P (fun n w ↦ z n w - reference s n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices ∀ᶠ i in highProbability P, |z i.1 i.2 - reference s i.1 i.2| < δ by
    simpa only [Real.norm_eq_abs, sub_zero, not_lt] using highProbability_iff.mp this
  let ε := min (δ / 8) (δ ^ 2 / 16)
  have hε : 0 < ε := by unfold ε; positivity
  filter_upwards [global_loss s hr hδ hε, hz ε hε] with i hi hx
  by_contra! hd
  have hl := hi.2.2 _ hx.1 hd
  have hu := mul_le_mul_of_nonneg_right (show ε ≤ δ / 8 from min_le_left _ _)
    (abs_nonneg (z i.1 i.2 - reference s i.1 i.2))
  linarith only [hl, hx.2, hu, mul_le_mul_of_nonneg_left hd hδ.le,
    show ε ≤ δ ^ 2 / 16 from min_le_right _ _, sq_pos_of_pos hδ]

theorem competitive_limit (hr : r ∈ Icc (-1) 1) {z : ℕ → Ω → ℝ}
    (hm : ∀ n, AEMeasurable (z n) P) (hz : Competitive s z) :
    TendstoInDistribution z atTop id (fun _ ↦ P) (gaussianReal 0 1) :=
  limit_of_sub_tendstoInMeasure (reference_limit s hr) hm (competitive_error s hr hz)

end Asymptotics.FKMLCritical
