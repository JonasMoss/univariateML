module

public import Asymptotics.Families.LogConcaveEmpirical

set_option linter.style.header false

/-! # A uniform population penalty for missing a window

A trial which fails to approximate the true log density anywhere on
a fixed window pays a fixed positive penalty there. Clipping the trial
from below leaves a single tail error controlled by the true entropy.

## Deviations

The reference density is strictly positive and its log is integrable
under its own law. The trial can have a different support.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.LogConcaveFit

structure Density (D : Set ℝ) (g : ℝ → ℝ) : Prop where
  support : MeasurableSet D
  meas : Measurable g
  concave : ConcaveOn ℝ D g
  integrable : IntegrableOn (fun z ↦ exp (g z)) D volume
  mass : (∫ z in D, exp (g z)) = 1

variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {f g : ℝ → ℝ} {D : Set ℝ}

omit [IsProbabilityMeasure ν] in
private theorem ratio (hf : Measurable f)
    (hν : ν = volume.withDensity (fun z ↦ ENNReal.ofReal (exp (f z))))
    (hg : Density D g) :
    Integrable (D.indicator (fun x ↦ exp (g x - f x))) ν ∧
      (∫ x, D.indicator (fun z ↦ exp (g z - f z)) x ∂ν) = 1 := by
  have he : (fun x ↦ (ENNReal.ofReal (exp (f x))).toReal •
      D.indicator (fun z ↦ exp (g z - f z)) x) = D.indicator (fun z ↦ exp (g z)) := by
    ext x
    by_cases hx : x ∈ D
    · simp only [indicator_of_mem hx, ENNReal.toReal_ofReal (exp_pos _).le, smul_eq_mul, exp_sub]
      field_simp [(exp_pos (f x)).ne']
    · simp [hx]
  have hm := hf.exp.ennreal_ofReal
  rw [hν, integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
    integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top), he,
    integral_indicator hg.support]
  exact ⟨hg.integrable.integrable_indicator hg.support, hg.mass⟩

private theorem strict_loss {ε : ℝ} (hε : 0 < ε) :
    ∃ δ : ℝ, 0 < δ ∧ δ ≤ 1 ∧ ∀ t : ℝ, ε ≤ |t| → t + 1 + δ ≤ exp t := by
  let d := min (exp (ε/2) - 1) (1 - exp (-ε/2))
  have hd : 0 < d := lt_min (sub_pos.mpr (one_lt_exp_iff.mpr (by positivity)))
    (sub_pos.mpr (exp_lt_one_iff.mpr (by linarith)))
  refine ⟨min 1 (d^2), lt_min one_pos (by positivity), min_le_left _ _, fun t ht ↦ ?_⟩
  have hb : d ≤ |exp (t/2) - 1| := by
    rcases le_abs.mp ht with ht|ht
    · apply (min_le_left _ _).trans
      apply le_trans _ (le_abs_self _)
      linarith [exp_le_exp.mpr (show ε/2 ≤ t/2 by linarith)]
    · apply (min_le_right _ _).trans
      apply le_trans _ (neg_le_abs _)
      linarith [exp_le_exp.mpr (show t/2 ≤ -ε/2 by linarith)]
  have h2 := pow_le_pow_left₀ hd.le hb 2
  rw [sq_abs] at h2
  have he : exp t = exp (t/2)^2 := by rw [sq, ← exp_add]; ring_nf
  nlinarith [add_one_le_exp (t/2), min_le_right (1 : ℝ) (d^2)]

theorem window_penalty (hf : Measurable f) (hi : Integrable f ν)
    (hν : ν = volume.withDensity (fun z ↦ ENNReal.ofReal (exp (f z))))
    {A : Set ℝ} (ha : MeasurableSet A) (ha' : 0 < ν A) {ε : ℝ} (hε : 0 < ε) :
    ∃ K > (0:ℝ), ∃ η > (0:ℝ), ∀ {D : Set ℝ} {g : ℝ → ℝ}, Density D g →
      Integrable (D.indicator (fun z ↦ max (g z + K) 0)) ν →
      (∀ z ∈ A, z ∈ D → ε ≤ |g z - f z|) →
      (∫ z, D.indicator (fun x ↦ max (g x + K) 0) z ∂ν) ≤ (∫ z, f z ∂ν) + K - η := by
  obtain ⟨δ, hd, hd1, hloss⟩ := strict_loss hε
  have hδ : 0 < ν.real A * δ := mul_pos (ENNReal.toReal_pos ha'.ne' (measure_ne_top _ _)) hd
  obtain ⟨M, hM, W, hw, hw', hwb⟩ := small_tail hf hi (half_pos hδ)
  let K := M + 1
  refine ⟨K, by unfold K; positivity, _, half_pos hδ, ?_⟩
  intro D g hg hc hgap
  obtain ⟨hr, hr'⟩ := ratio hf hν hg
  let R := D.indicator (fun z ↦ exp (g z - f z))
  let L := A.indicator (fun _ ↦ δ)
  have hL : Integrable L ν := (integrable_const _).indicator ha
  have hle (z : ℝ) : D.indicator (fun x ↦ max (g x + K) 0) z + L z ≤
      R z + f z + (K - 1) + W z := by
    have hwz := hwb z
    have hLz : L z ≤ 1 := by
      by_cases hz : z ∈ A
      · simpa only [L, indicator_of_mem hz] using hd1
      · simp [L, hz]
    have h0 : L z ≤ R z + f z + (K - 1) + W z := by
      have hrz : 0 ≤ R z := indicator_nonneg (fun _ _ ↦ (exp_pos _).le) _
      unfold K
      linarith [hwz.2]
    by_cases hz : z ∈ D
    · rw [indicator_of_mem hz, ← max_add_add_right]
      refine max_le ?_ (by simpa using h0)
      rw [show R z = exp (g z - f z) from indicator_of_mem hz _]
      by_cases haZ : z ∈ A
      · rw [show L z = δ from indicator_of_mem haZ _]
        linarith [hloss _ (hgap z haZ hz), hwz.1]
      · rw [show L z = 0 from indicator_of_notMem haZ _]
        linarith [add_one_le_exp (g z - f z), hwz.1]
    · simpa only [indicator_of_notMem hz, zero_add] using h0
  have h := integral_mono (hc.add hL) (((hr.add hi).add (integrable_const (K-1))).add hw) hle
  rw [integral_add' hc hL, integral_add' ((hr.add hi).add (integrable_const (K-1))) hw,
    integral_add' (hr.add hi) (integrable_const (K-1)), integral_add' hr hi, hr',
    integral_const, probReal_univ, one_smul, show (∫ z, L z ∂ν) = ν.real A * δ by
      rw [show L = A.indicator (fun _ ↦ δ) from rfl,
        integral_indicator ha, setIntegral_const, smul_eq_mul]] at h
  linarith only [h, hw']

end Asymptotics.LogConcaveFit
end
