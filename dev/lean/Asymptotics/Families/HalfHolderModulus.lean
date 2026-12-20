module

public import Asymptotics.Chaining.Equicontinuity

set_option linter.style.header false

/-! # Root-n empirical increments for half-Hölder classes

A tenth moment of a pointwise half-Hölder envelope gives distance
exponent five. This leaves room for four varying parameters.

## Deviations

The index set is compact in Euclidean space of dimension one to four.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Chaining
noncomputable section

open ProbabilityTheory Metric
open scoped NNReal ENNReal
variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MetricSpace T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

theorem half_holder_moments {f : T → X → ℝ} {B : X → ℝ}
    (h10 : ∀ t, MemLp (f t) 10 ν) (hb : MemLp B 10 ν)
    (hl : ∀ s t x, |f s x - f t x| ≤ B x * √(dist s t)) :
    ∃ L : ℝ≥0, ∀ s t, (∫ x, (f s x - f t x) ^ 10 ∂ν) ≤ (L : ℝ) ^ 10 * dist s t ^ 5 := by
  let m := ∫ x, B x ^ 10 ∂ν
  let L : ℝ≥0 := ⟨1 + |m|, by positivity⟩
  have hm : m ≤ (L : ℝ) ^ 10 :=
    (le_abs_self _).trans ((le_add_of_nonneg_left zero_le_one).trans
      (le_self_pow₀ (le_add_of_nonneg_right (abs_nonneg _)) (by norm_num)))
  refine ⟨L, fun s t ↦ ?_⟩
  have hi : Integrable (fun x ↦ (f s x - f t x) ^ 10) ν :=
    integrable_pow_of_memLp ((h10 s).sub (h10 t)) 10 (by norm_num)
  refine le_trans ?_ (mul_le_mul_of_nonneg_right hm (pow_nonneg dist_nonneg 5))
  unfold m
  rw [← integral_mul_const]
  apply integral_mono hi ((integrable_pow_of_memLp hb 10 (by norm_num)).mul_const _)
  intro x
  have h := pow_le_pow_left₀ (abs_nonneg _) (hl s t x) 10
  rw [Even.pow_abs (by decide : Even 10), mul_pow,
    show (√(dist s t)) ^ 10 = dist s t ^ 5 by
      rw [show 10 = 2 * 5 from rfl, pow_mul, sq_sqrt dist_nonneg]] at h
  exact h

theorem half_holder_local {d : ℕ} (hd : 0 < d) (hd' : d < 5)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    (s : IIDSample P ν) (f : K → X → ℝ) (t₀ : K) (hf : ∀ t, Measurable (f t))
    (h10 : ∀ t, MemLp (f t) 10 ν) {B : X → ℝ} (hb : MemLp B 10 ν)
    (hl : ∀ u t x, |f u x - f t x| ≤ B x * √(dist u t))
    (ε : ℝ) (hε : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∀ n,
      P {w | ¬ ∀ t, dist t t₀ < δ →
        |empiricalProcess s f n t w - empiricalProcess s f n t₀ w| < ε} < η := by
  obtain ⟨c, hc, hcov⟩ := compact_subtype_coveringExponent hd hK
  obtain ⟨L, hlip⟩ := half_holder_moments h10 hb hl
  have hpath (x : X) : Continuous (fun t ↦ f t x) := by
    apply continuous_iff_continuousAt.mpr
    intro t
    rw [ContinuousAt, tendsto_iff_dist_tendsto_zero]
    have h : Continuous (fun u : K ↦ B x * √(dist u t)) := by fun_prop
    refine squeeze_zero (g := fun u ↦ B x * √(dist u t))
      (fun _ ↦ dist_nonneg) (fun u ↦ ?_) ?_
    · rw [Real.dist_eq]
      exact hl u t x
    simpa using (h.continuousAt (x := t)).tendsto
  apply local_oscillation (β := 1 / 20) hcov hc.ne (by positivity)
    (by norm_num : (0 : ℝ) < 10) (by exact_mod_cast hd' : (d : ℝ) < 5) (by norm_num) ?_
    (empiricalProcess_kolmogorov (p := 10) (by decide) s f hf h10 (L ^ 10) (q := 5)
      (by norm_num) fun u t ↦ by simpa only [NNReal.coe_pow, Real.rpow_ofNat] using hlip u t)
    (empiricalProcess_continuous_of_pow (by decide) (by decide) (by decide) s f h10 L hlip hpath)
    t₀ ε hε η hη
  have h : (d : ℝ) ≤ 4 := by exact_mod_cast (show d ≤ 4 by omega)
  norm_num
  linarith

end
end Asymptotics.Chaining
end
