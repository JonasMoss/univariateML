module

public import Asymptotics.Families.SkewTFaceCurvature
public import Asymptotics.Families.Supp3STSymmetric
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Integrating two-sided log kernel remainders

Use a shifted normalized kernel to compare two marginal slopes. The
integrated first order change in the normalized density vanishes.

## Deviations

A common latent slope need not be measurable. Only the approximating
functions and bounding envelopes are integrated.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section
open Twopiece3NormalDirect Supp3STDirectLip SkewStudentNormalCDF
open SkewTFace StudentConditionalTail Face.Lines
local notation "p₀" => Singular.SkewNormal.truth

open Singular.SkewNormal (expQuotient expQuotient_bound expQuotient_identity)

/-- The numerator integrates to the marginal log increment. -/
def corrected (p r v t : ℝ) := (p * v + (r - p)) / t

theorem corrected_bound {p r v t g d A B C : ℝ}
    (hp : 0 < p) (hr : 0 < r) (ht : 0 < t)
    (hlog : log r - log p = g - v)
    (he : |g - d * t| ≤ A * t ^ 2)
    (h₁ : |g - v| ≤ B * t) (h₂ : |g - v| ≤ C * t) :
    |corrected p r v t - p * d| ≤ (p * (A + B ^ 2) + r * C ^ 2) * t := by
  let u := g - v
  have hu : exp u = r / p := by rw [show u = _ from hlog.symm, exp_sub, exp_log hr, exp_log hp]
  have ha : |r - p - p * u| ≤ (p + r) * u ^ 2 := by
    have hh := expQuotient_bound u
    have hq := mul_le_mul_of_nonneg_left hh hp.le
    rw [mul_div_assoc', mul_add, mul_one, hu, mul_div_cancel₀ _ hp.ne'] at hq
    have hh' : |p * expQuotient u| ≤ p + r := by
      rw [abs_mul, abs_of_pos hp]
      linarith
    have hh'' := mul_le_mul_of_nonneg_right hh' (sq_nonneg u)
    rw [← abs_of_nonneg (sq_nonneg u)] at hh''
    rw [← abs_mul, mul_assoc, expQuotient_identity, hu, mul_sub, mul_sub,
      mul_div_cancel₀ _ hp.ne', mul_one, abs_of_nonneg (sq_nonneg u)] at hh''
    exact hh''
  have hb : u ^ 2 ≤ (B * t) ^ 2 := by simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h₁ 2
  have hc : u ^ 2 ≤ (C * t) ^ 2 := by simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h₂ 2
  rw [corrected, div_sub' ht.ne', abs_div, abs_of_pos ht, div_le_iff₀ ht]
  rw [show p * v + (r - p) - t * (p * d) = p * (g - d * t) + (r - p - p * u) by unfold u; ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul, abs_of_pos hp]
  linarith only [ha, mul_le_mul_of_nonneg_left he hp.le,
    mul_le_mul_of_nonneg_left hb hp.le, mul_le_mul_of_nonneg_left hc hr.le]

theorem integrate_corrected {μ : Measure ℝ} {p r : ℝ → ℝ} (hp : Integrable p μ)
    (hr : Integrable r μ) (hp' : ∫ x, p x ∂μ = 1) (hr' : ∫ x, r x ∂μ = 1)
    (v t : ℝ) :
    Integrable (fun x ↦ corrected (p x) (r x) v t) μ ∧
    (∫ x, corrected (p x) (r x) v t ∂μ) = v / t := by
  refine ⟨((hp.mul_const v).add (hr.sub hp)).div_const _, ?_⟩
  unfold corrected
  erw [integral_div, integral_add (hp.mul_const v) (hr.sub hp),
    integral_mul_const, integral_sub hr hp, hp', hr']
  ring

theorem integrate_compare {μ : Measure ℝ} {f g A B : ℝ → ℝ}
    (hf : Integrable f μ) (hg : Integrable g μ) (ha : Integrable A μ) (hb : Integrable B μ)
    (h : ∀ᵐ x ∂μ, ∃ d : ℝ, |f x - d| ≤ A x ∧ |g x - d| ≤ B x) :
    |(∫ x, f x ∂μ) - ∫ x, g x ∂μ| ≤ (∫ x, A x ∂μ) + ∫ x, B x ∂μ := by
  rw [← integral_sub hf hg, ← integral_add ha hb]
  refine abs_integral_le_integral_abs.trans (integral_mono_ae (hf.sub hg).abs (ha.add hb) ?_)
  filter_upwards [h] with x hx
  obtain ⟨d, hi, hj⟩ := hx
  exact (abs_sub_le (f x) d (g x)).trans (add_le_add hi ((abs_sub_comm _ _).le.trans hj))


theorem marginal_integral {μ : Measure ℝ} {R E : ℝ → ℝ → ℝ} {L : ℝ → ℝ}
    {δ C : ℝ}
    (hδ : 0 < δ)
    (hr : ∀ t ∈ Icc (0 : ℝ) δ, Integrable (R t) μ ∧ (∫ x, R t x ∂μ) = 1)
    (he : ∀ t ∈ Ioc (0 : ℝ) δ, Integrable (E t) μ ∧ (∫ x, E t x ∂μ) ≤ C * t)
    (hh : ∀ᵐ x ∂μ, ∃ d : ℝ, ∀ t ∈ Ioc (0 : ℝ) δ,
      |corrected (R 0 x) (R t x) (L t - L 0) t - d| ≤ E t x)
    {v : ℝ} (hd : HasDerivWithinAt L v (Icc 0 1) 0) :
    ∀ t ∈ Icc (0 : ℝ) δ, |L t - L 0 - t * v| ≤ C * t ^ 2 := by
  intro t ht
  rcases ht.1.eq_or_lt with h|hp
  · simp [← h]
  have ht' : t ∈ Ioc (0 : ℝ) δ := ⟨hp, ht.2⟩
  have h₀ := hr 0 ⟨le_rfl, hδ.le⟩
  have hlim : Tendsto (fun u ↦ (L u - L 0) / u) (𝓝[>] (0 : ℝ)) (𝓝 v) := by
    have hm : 𝓝[>] (0 : ℝ) ≤ 𝓝[Icc 0 1 \ {(0 : ℝ)}] (0 : ℝ) := by
      apply le_inf nhdsWithin_le_nhds
      rw [le_principal_iff]
      filter_upwards [Ioc_mem_nhdsGT (zero_lt_one : (0:ℝ) < 1)] with u hu
      exact ⟨⟨hu.1.le, hu.2⟩, hu.1.ne'⟩
    simpa only [funext (slope_def_field L 0), sub_zero] using
      (hasDerivWithinAt_iff_tendsto_slope.mp hd).mono_left hm
  have hmain : |(L t - L 0) / t - v| ≤ C * t := by
    have h' := (tendsto_const_nhds (x := (L t - L 0) / t) |>.sub hlim).abs
    have h'' : Tendsto (fun u : ℝ ↦ C * t + C * u) (𝓝[>] 0) (𝓝 (C * t)) := by
      have hi : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) :=
        tendsto_id.mono_left nhdsWithin_le_nhds
      simpa using (hi.const_mul C).const_add (C * t)
    apply le_of_tendsto_of_tendsto h' h''
    filter_upwards [Ioc_mem_nhdsGT hδ] with u hu
    have h₁ := hr t ht
    have h₂ := hr u ⟨hu.1.le, hu.2⟩
    have a := integrate_corrected h₀.1 h₁.1 h₀.2 h₁.2 (L t - L 0) t
    have b := integrate_corrected h₀.1 h₂.1 h₀.2 h₂.2 (L u - L 0) u
    rw [← a.2, ← b.2]
    refine (integrate_compare a.1 b.1 (he t ht').1 (he u hu).1 ?_).trans
      (add_le_add (he t ht').2 (he u hu).2)
    filter_upwards [hh] with x hx
    obtain ⟨d, h⟩ := hx
    exact ⟨d, h _ ht', h _ hu⟩
  rw [div_sub' hp.ne', abs_div, abs_of_pos hp, div_le_iff₀ hp] at hmain
  simpa only [sq, mul_assoc] using hmain

end
end Asymptotics.SkewTSym
end
