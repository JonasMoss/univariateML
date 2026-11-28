module

public import UnivariateML.Family.GB4Modal
public import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

/-! Normal limit at vanishing power, including observations with moving
distances from the mode. -/

@[expose] public section

open Real Filter Set MeasureTheory Topology

namespace UnivariateML.GB4Normal

open GB4Modal

noncomputable section

private theorem loss_limit {ι : Type*} {l : Filter ι} {v a p q d : ι → ℝ}
    {C t : ℝ} (ha : Tendsto a l (𝓝 0)) (hd : Tendsto d l (𝓝 t))
    (hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < p j ∧ 0 < q j)
    (hC : Tendsto (fun j ↦ curvature (a j) (p j) (q j)) l (𝓝 C)) :
    Tendsto (fun j ↦ modalLoss (v j) (a j) (p j) (q j) (d j)) l (𝓝 (C * t ^ 2 / 2)) := by
  let R := |t| + 1
  have hR : |t| < R := by dsimp [R]; linarith
  have hb := hd.abs.eventually (Iio_mem_nhds hR)
  have he (k : ℝ) : Tendsto (fun j ↦ exp (k * (a j * R))) l (𝓝 1) := by
    simpa using ((ha.mul_const R).const_mul k).rexp
  have hlim (k : ℝ) : Tendsto (fun j ↦
      curvature (a j) (p j) (q j) * exp (k * (a j * R)) * d j ^ 2 / 2)
      l (𝓝 (C * t ^ 2 / 2)) := by
    simpa only [mul_one] using ((hC.mul (he k)).mul (hd.pow 2)).div_const 2
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' (hlim (-3)) (hlim 3) ?_ ?_
  · filter_upwards [hpos, hb] with j hj hbj
    exact (quadratic_comparison (v j) hj.1 hj.2.1 hj.2.2 hbj.le).1
  · filter_upwards [hpos, hb] with j hj hbj
    exact (quadratic_comparison (v j) hj.1 hj.2.1 hj.2.2 hbj.le).2

/-- At vanishing power and positive limiting modal curvature, the normalized
density converges to a Gaussian even at moving offsets from the mode. -/
theorem normal_trace {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q d : ι → ℝ} {C t : ℝ} (hC₀ : 0 < C)
    (ha : Tendsto a l (𝓝 0)) (hd : Tendsto d l (𝓝 t))
    (hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < p j ∧ 0 < q j)
    (hC : Tendsto (fun j ↦ curvature (a j) (p j) (q j)) l (𝓝 C)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l
      (𝓝 (exp (-(C / 2) * t ^ 2) / sqrt (π / (C / 2)))) := by
  let U (j : ι) := modalLoss (v j) (a j) (p j) (q j)
  let g (x : ℝ) := exp (-(C / 2) * x ^ 2)
  have hfixed (x : ℝ) : Tendsto (fun j ↦ U j x) l (𝓝 (C * x ^ 2 / 2)) :=
    loss_limit (v := v) ha tendsto_const_nhds hpos hC
  have hδ : 0 < C / 4 := by positivity
  have hl := (hfixed (-1)).eventually (Ioi_mem_nhds (show C / 4 < C * (-1) ^ 2 / 2 by
    nlinarith only [hC₀]))
  have hr := (hfixed 1).eventually (Ioi_mem_nhds (show C / 4 < C * 1 ^ 2 / 2 by
    nlinarith only [hC₀]))
  have ht : ∀ᵐ x ∂volume, Tendsto (fun j ↦ exp (-U j x)) l (𝓝 (g x)) := by
    apply ae_of_all
    intro x
    convert (hfixed x).neg.rexp using 2
    dsimp [g]
    ring
  have hI := reciprocal_peak_limit hδ hpos (hl.mono fun _ h ↦ h.le)
    (hr.mono fun _ h ↦ h.le) ht
  change Tendsto _ _ (𝓝 (∫ x, exp (-(C / 2) * x ^ 2))) at hI
  rw [integral_gaussian] at hI
  have hI₀ : 0 < sqrt (π / (C / 2)) := by positivity
  have hm : Tendsto (fun j ↦ exp (-U j (d j))) l (𝓝 (g t)) := by
    convert (loss_limit (v := v) ha hd hpos hC).neg.rexp using 2
    dsimp [g]
    ring
  exact (hm.div hI hI₀.ne').congr (fun j ↦ density_eq_kernel (v j) (a j) (p j) (q j) (d j))

/-- Every positive-curvature Gaussian trace is realized by equal beta
shapes at vanishing power. -/
theorem normal_path {n : ℕ} (y : Fin n → ℝ) (m : ℝ) {C : ℝ} (hC : 0 < C) :
    ∃ a p q v : ℕ → ℝ, (∀ j, 0 < a j ∧ 0 < p j ∧ 0 < q j) ∧
      Tendsto a atTop (𝓝 0) ∧ ∀ i,
      Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i)))
        atTop (𝓝 (exp (-(C / 2) * (y i - m) ^ 2) / sqrt (π / (C / 2)))) := by
  let a (j : ℕ) : ℝ := (j + 1)⁻¹
  let p (j : ℕ) : ℝ := 2 * C / (a j) ^ 2
  have hap (j : ℕ) : 0 < a j := by dsimp [a]; positivity
  have hpp (j : ℕ) : 0 < p j := by dsimp [p]; positivity
  have ha : Tendsto a atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp
      (tendsto_atTop_add_const_right atTop (1 : ℝ) tendsto_natCast_atTop_atTop)
  have hc (j : ℕ) : curvature (a j) (p j) (p j) = C := by
    unfold curvature
    rw [show p j + p j = 2 * p j by ring]
    field_simp [(hpp j).ne']
    have he : a j ^ 2 * p j = 2 * C := by
      dsimp [p]; field_simp [(hap j).ne']
    exact he
  refine ⟨a, p, p, fun _ ↦ m, fun j ↦ ⟨hap j, hpp j, hpp j⟩, ha, fun i ↦ ?_⟩
  have hm (j : ℕ) : mode m (a j) (p j) (p j) = m := by
    simp [mode, (hpp j).ne']
  have ht := normal_trace (v := fun _ ↦ m) (d := fun _ ↦ y i - m)
    hC ha tendsto_const_nhds (.of_forall fun j ↦ ⟨hap j, hpp j, hpp j⟩)
    (by simpa only [hc] using (tendsto_const_nhds : Tendsto (fun _ : ℕ ↦ C) atTop (𝓝 C)))
  simpa only [hm, ← add_sub_assoc, add_sub_cancel_left] using ht

end
end UnivariateML.GB4Normal
end
