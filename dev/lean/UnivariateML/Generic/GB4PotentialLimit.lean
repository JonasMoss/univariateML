module

public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.Calculus.MeanValue
public import Mathlib.MeasureTheory.Integral.DominatedConvergence
public import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus

set_option linter.style.header false

/-! Convergence of centered convex potentials at moving arguments. -/

@[expose] public section

open Filter Set MeasureTheory Topology

namespace UnivariateML.GB4PotentialLimit

/-- Pointwise convergence of the continuous slopes of centered convex
potentials gives convergence of the potentials at converging offsets. -/
theorem tendsto_of_slope {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {U S : ι → ℝ → ℝ} {V T : ℝ → ℝ} {d : ι → ℝ} {t : ℝ}
    (hd : Tendsto d l (𝓝 t))
    (hU : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ Continuous (S j) ∧
      ∀ x, HasDerivAt (U j) (S j x) x)
    (hV : V 0 = 0) (hT : Continuous T) (hder : ∀ x, HasDerivAt V (T x) x)
    (hs : ∀ x, Tendsto (fun j ↦ S j x) l (𝓝 (T x))) :
    Tendsto (fun j ↦ U j (d j)) l (𝓝 (V t)) := by
  let R := |t| + 1
  let B := max ‖T (-R)‖ ‖T R‖ + 1
  have hR : |t| < R := by dsimp [R]; linarith
  have ht : t ∈ Icc (-R) R := abs_le.mp hR.le
  have h0 : (0 : ℝ) ∈ Icc (-R) R := abs_le.mp (by
    rw [abs_zero]; exact (abs_nonneg _).trans hR.le)
  have hB (j : ι) (hj : ConvexOn ℝ univ (U j) ∧ ∀ x, HasDerivAt (U j) (S j x) x)
      (hl : ‖S j (-R)‖ < B) (hr : ‖S j R‖ < B) :
      ∀ x ∈ Icc (-R) R, ‖S j x‖ ≤ B := by
    have hm := hj.1.monotoneOn_deriv (fun x _ ↦ (hj.2 x).differentiableAt)
    intro x hx
    have hL := hm (mem_univ (-R)) (mem_univ x) hx.1
    have hR := hm (mem_univ x) (mem_univ R) hx.2
    simp only [(hj.2 _).deriv] at hL hR
    simp only [Real.norm_eq_abs] at hl hr ⊢
    exact abs_le.mpr ⟨(abs_lt.mp hl).1.le.trans hL, hR.trans (abs_lt.mp hr).2.le⟩
  have hleft : ‖T (-R)‖ < B := (le_max_left _ _).trans_lt (lt_add_one _)
  have hright : ‖T R‖ < B := (le_max_right _ _).trans_lt (lt_add_one _)
  have hb : ∀ᶠ j in l, ∀ x ∈ Icc (-R) R, ‖S j x‖ ≤ B := by
    filter_upwards [hU, (hs (-R)).norm.eventually (Iio_mem_nhds hleft),
      (hs R).norm.eventually (Iio_mem_nhds hright)] with j hj hl hr
    exact hB j ⟨hj.1, hj.2.2.2⟩ hl hr
  have hI := intervalIntegral.tendsto_integral_filter_of_dominated_convergence
    (a := 0) (b := t) (μ := volume) (fun _ ↦ B)
    (hU.mono fun _ hj ↦ hj.2.2.1.aestronglyMeasurable)
    (hb.mono fun _ hj ↦ ae_of_all _ fun _ hx ↦ hj _ (uIcc_subset_Icc h0 ht
      (uIoc_subset_uIcc hx)))
    (continuous_const.intervalIntegrable _ _) (ae_of_all _ fun x _ ↦ hs x)
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun x _ ↦ hder x)
    (hT.intervalIntegrable _ _), hV, sub_zero] at hI
  have hfixed : Tendsto (fun j ↦ U j t) l (𝓝 (V t)) := by
    apply hI.congr'
    filter_upwards [hU] with j hj
    rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun x _ ↦ hj.2.2.2 x)
      (hj.2.2.1.intervalIntegrable _ _), hj.2.1, sub_zero]
  have hd' := hd.abs.eventually (Iio_mem_nhds hR)
  have he : ∀ᶠ j in l, ‖U j (d j) - U j t‖ ≤ B * ‖d j - t‖ := by
    filter_upwards [hU, hb, hd'] with j hj hbj hdj
    exact Convex.norm_image_sub_le_of_norm_deriv_le
      (fun x _ ↦ (hj.2.2.2 x).differentiableAt)
      (fun x hx ↦ by rw [(hj.2.2.2 x).deriv]; exact hbj x hx)
      (convex_Icc (-R) R) ht (abs_le.mp hdj.le)
  have herror : Tendsto (fun j ↦ U j (d j) - U j t) l (𝓝 0) := by
    apply squeeze_zero_norm' he
    simpa only [sub_self, norm_zero, mul_zero] using (hd.sub_const t).norm.const_mul B
  simpa only [zero_add, sub_add_cancel] using herror.add hfixed

end UnivariateML.GB4PotentialLimit
end
