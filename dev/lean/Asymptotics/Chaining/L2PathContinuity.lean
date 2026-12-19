module
public import Asymptotics.Chaining.L2PathShell
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Chaining

variable {X T : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]
  {l : Filter T} [l.IsCountablyGenerated]

/-- A real-valued score field with pointwise almost-everywhere convergence
and convergence of its squared norms is continuous in L2. The proof
uses two truncated integrands, so there is no fixed pointwise envelope
for the moving singularity. -/
theorem l2_continuity_of_square_integrals
    (F : T → X → ℝ) (f : X → ℝ) (hf : MemLp f 2 ν)
    (hF : ∀ᶠ t in l, MemLp (F t) 2 ν)
    (hlim : ∀ᵐ x ∂ν, Tendsto (fun t ↦ F t x) l (𝓝 (f x)))
    (hNorm : Tendsto (fun t ↦ ∫ x,F t x^2 ∂ν) l (𝓝 (∫ x,f x^2 ∂ν))) :
    Tendsto (fun t ↦ ∫ x,(F t x-f x)^2 ∂ν) l (𝓝 0) := by
  let A (t : T) (x : X) := min (F t x^2) (f x^2)
  let B (t : T) (x : X) := min ((F t x-f x)^2) (4*f x^2)
  let C (t : T) (x : X) := |F t x^2-f x^2|
  have hAi : ∀ᶠ t in l, Integrable (A t) ν := by
    filter_upwards [hF] with t ht
    apply hf.integrable_sq.mono' (((ht.aemeasurable.pow_const 2).min (hf.aemeasurable.pow_const 2)).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_of_nonneg (le_min (sq_nonneg _) (sq_nonneg _))]
      exact min_le_right _ _
  have hAlim : Tendsto (fun t ↦ ∫ x,A t x ∂ν) l (𝓝 (∫ x,f x^2 ∂ν)) := by
    apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ f x^2)
    · exact hAi.mono fun t ht ↦ ht.aestronglyMeasurable
    · exact Eventually.of_forall fun t ↦ ae_of_all _ fun x ↦ by
        rw [Real.norm_of_nonneg (le_min (sq_nonneg _) (sq_nonneg _))]
        exact min_le_right _ _
    · exact hf.integrable_sq
    · filter_upwards [hlim] with x hx
      have h := (hx.pow 2).min (tendsto_const_nhds (x := f x^2))
      rw [min_self] at h
      exact h
  have hClim : Tendsto (fun t ↦ ∫ x,C t x ∂ν) l (𝓝 0) := by
    have h := (hNorm.add (tendsto_const_nhds (x := ∫ x,f x^2 ∂ν))).sub (hAlim.const_mul 2)
    have h' : Tendsto (fun t ↦ (∫ x,F t x^2 ∂ν)+(∫ x,f x^2 ∂ν)-2*(∫ x,A t x ∂ν))
        l (𝓝 0) := by
      have hzero : (∫ x,f x^2 ∂ν)+(∫ x,f x^2 ∂ν)-2*(∫ x,f x^2 ∂ν)=0 := by ring
      rwa [hzero] at h
    apply h'.congr'
    filter_upwards [hF,hAi] with t ht hAi'
    have he (x : X) : C t x = F t x^2+f x^2-2*A t x := by
      dsimp [C,A]
      rcases le_total (F t x^2) (f x^2) with h | h
      · rw [min_eq_left h,abs_of_nonpos (sub_nonpos.mpr h)]; ring
      · rw [min_eq_right h,abs_of_nonneg (sub_nonneg.mpr h)]; ring
    simp_rw [he]
    have hi := integral_sub (ht.integrable_sq.add hf.integrable_sq) (hAi'.const_mul (2:ℝ))
    simp only [Pi.add_apply] at hi
    rw [hi,integral_add ht.integrable_sq hf.integrable_sq,integral_const_mul]
  have hBi : ∀ᶠ t in l, Integrable (B t) ν := by
    filter_upwards [hF] with t ht
    apply (hf.integrable_sq.const_mul 4).mono'
      ((((ht.aemeasurable.sub hf.aemeasurable).pow_const 2).min
        (hf.aemeasurable.pow_const 2 |>.const_mul 4)).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_of_nonneg (le_min (sq_nonneg _) (by positivity))]
      exact min_le_right _ _
  have hBlim : Tendsto (fun t ↦ ∫ x,B t x ∂ν) l (𝓝 0) := by
    have h : Tendsto (fun t ↦ ∫ x,B t x ∂ν) l (𝓝 (∫ _ : X, (0:ℝ) ∂ν)) := by
      apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ 4*f x^2)
      · exact hBi.mono fun t ht ↦ ht.aestronglyMeasurable
      · exact Eventually.of_forall fun t ↦ ae_of_all _ fun x ↦ by
          rw [Real.norm_of_nonneg (le_min (sq_nonneg _) (by positivity))]
          exact min_le_right _ _
      · exact hf.integrable_sq.const_mul _
      · filter_upwards [hlim] with x hx
        have h := ((hx.sub_const (f x)).pow 2).min
          (tendsto_const_nhds (x := 4*f x^2))
        have he : min ((f x-f x)^2) (4*f x^2)=0 := by
          simp [show 0≤4*f x^2 by positivity]
        rw [he] at h
        exact h
    simpa using h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using (hClim.const_mul 2).add hBlim)
    (Eventually.of_forall fun t ↦ integral_nonneg fun x ↦ sq_nonneg _)
  filter_upwards [hF,hBi] with t ht hb
  have hiC : Integrable (C t) ν := (ht.integrable_sq.sub hf.integrable_sq).abs
  rw [← integral_const_mul,← integral_add (hiC.const_mul 2) hb]
  apply integral_mono (ht.sub hf).integrable_sq ((hiC.const_mul 2).add hb)
  intro x
  change (F t x-f x)^2 ≤ 2*|F t x^2-f x^2|+min ((F t x-f x)^2) (4*f x^2)
  rcases le_total ((F t x-f x)^2) (4*f x^2) with h | h
  · rw [min_eq_left h]
    linarith [abs_nonneg (F t x^2-f x^2)]
  · rw [min_eq_right h]
    nlinarith only [sq_nonneg (F t x+f x),le_abs_self (F t x^2-f x^2)]

end Asymptotics.Chaining
end
