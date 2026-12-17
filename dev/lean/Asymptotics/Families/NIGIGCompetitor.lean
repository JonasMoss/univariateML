module

public import Asymptotics.Families.NIGIGExpansionSample
public import Asymptotics.Families.NIGSecondIGTrace

set_option linter.style.header false

/-! # Comparing finite NIG likelihoods with translated IG trials

Every upper bound on finite NIG log likelihoods also bounds a translated
inverse Gaussian trial supported on the sample. The approximating finite
parameters share the shift, so one path suffices for the full sample.
Almost surely each bounded root-n window is eventually supported.

## Deviations

The chart uses the right orientation and a strictly positive rate.
The support assertion is for the centered inverse Gaussian law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGIGCompetitor
open NIGDistinctEscape NIGContinuationIGLaw NIGSecondIGTrace NIGIGExpansion

theorem logModel_chart {p : Param} (hp : p ∈ feasible) (hβ : 0 ≤ p.2.1) (x : ℝ) :
    logModel (chart p).1 (chart p).2.1 (chart p).2.2.1 (chart p).2.2.2 x = nigLog x p := by
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  have hd : p.1 * p.2.2.1 ^ 2 * p.1⁻¹ = p.2.2.1 ^ 2 := by field_simp
  simp only [chart,logModel,ite_eq_right (inv_pos.mpr ha).ne',one_div,inv_inv,
    abs_of_nonneg hβ,sub_sub_cancel,hd,sqrt_sq hp.1.le,nigLog,observationDensity]

theorem likelihood_le {H T m r B : ℝ} {n : ℕ}
    (hH : 0 < H) (hT : 0 < T) (hr : 0 ≤ r) (hrt : r * T < 1)
    (y : ℕ → ℝ) (hy : ∀ i < n, m < y i)
    (hb : ∀ p ∈ feasible, ∑ i ∈ Finset.range n, nigLog (y i) p ≤ B) :
    ∑ i ∈ Finset.range n, logModel H T m r (y i) ≤ B := by
  rcases hr.eq_or_lt with h | h
  · subst r
    let q (a : ℝ) : Param := (a, a - T, sqrt (H / a), m)
    have hlim : Tendsto (fun a : ℝ ↦ ∑ i ∈ Finset.range n, nigLog (y i) (q a)) atTop
        (𝓝 (∑ i ∈ Finset.range n, logModel H T m 0 (y i))) := by
      apply tendsto_finsetSum
      intro i hi
      have hx := (NIGContinuationIGIdentify.side_pos_iff (t := T) hH).mpr
        (sub_pos.mpr (hy i (Finset.mem_range.mp hi)))
      rw [logModel,ite_eq_left rfl]
      exact (Real.continuousAt_log hx.ne').tendsto.comp (ig_face_path hH hT (y i - m)).2
    apply le_of_tendsto hlim
    filter_upwards [(ig_face_path hH hT 0).1] with a ha
    exact hb (q a) ha
  · have hβ : 0 < 1 / r - T := sub_pos.mpr ((lt_div_iff₀ h).mpr (by rwa [mul_comm]))
    have hp : (1 / r, 1 / r - T, sqrt (H * r), m) ∈ feasible := by
      refine ⟨sqrt_pos.mpr (mul_pos hH h),?_⟩
      change |1 / r - T| < 1 / r
      rw [abs_of_pos hβ]
      exact sub_lt_self _ hT
    simp only [logModel,ite_eq_right h.ne']
    exact hb _ hp

theorem support_window {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {h t : ℝ} (hh : 0 < h) (ht : 0 < t)
    (s : IIDSample P (law h t)) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, 0 < R → ∀ᶠ n : ℕ in atTop,
      ∀ i < n, R * (sqrt (n : ℝ))⁻¹ < s.obs i ω := by
  have hall := ae_all_iff.mpr fun k : ℕ ↦
    NIGSecondIGWindow.safe_window hh ht (R := (k : ℝ) + 1) (by positivity) s
  filter_upwards [hall] with ω hw
  intro R hR
  obtain ⟨k,hk⟩ := exists_nat_gt R
  filter_upwards [hw k, eventually_gt_atTop (0:ℕ)] with n hn hn'
  intro i hi
  apply lt_of_lt_of_le _ (hn i hi)
  rw [← div_eq_mul_inv]
  exact div_lt_div_of_pos_right (by linarith only [hk,hR]) (by positivity)

end Asymptotics.NIGIGCompetitor
