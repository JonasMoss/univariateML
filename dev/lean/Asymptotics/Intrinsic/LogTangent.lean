module

public import Asymptotics.Intrinsic.Pointwise
import all Asymptotics.Intrinsic.Envelope

set_option linter.style.header false

/-! # From likelihood ratios to dominated root tangency

## Deviations

This sufficient condition uses a common carrier near the truth. The
root theorem itself permits moving support. The log expansion uses
the specified projected tangent representatives.
-/
@[expose] public section
open MeasureTheory Real
namespace Asymptotics.Intrinsic

/-- The density gap splits into the Hellinger integrand and a
nonnegative correction for the log-to-root linearization. -/
theorem root_gap {p q u : ℝ} (hp : 0 ≤ p) (he : q = p * exp u) :
    (√q - √p)^2 ≤ q - p - p*u := by
  have hs : √q = √p * exp (u/2) := by
    rw [he,sqrt_mul hp,show exp u = exp (u/2)^2 by
      rw [sq,← exp_add,add_halves],sqrt_sq (exp_pos _).le]
  have hn : 0 ≤ q := he ▸ mul_nonneg hp (exp_pos _).le
  have ht : √q * √p = p * exp (u/2) := by
    rw [hs,mul_right_comm,← sq,sq_sqrt hp]
  nlinarith only [ht,sq_sqrt hp,sq_sqrt hn,
    mul_le_mul_of_nonneg_left (add_one_le_exp (u/2)) hp]

private theorem root_error {p q u v K t r : ℝ} (hp : 0 ≤ p)
    (he : q = p * exp u) (hr : 0 < r) (hu : |u| ≤ K*r) (hsmall : K*r ≤ 1)
    (hlim : √p*K^2*r ≤ t) (hv : |√p*u-v| ≤ t*r) :
    |2*(√q-√p)-v| ≤ (t+t)*r := by
  have hs : √q = √p * exp (u/2) := by
    rw [he,sqrt_mul hp,show exp u = exp (u/2)^2 by
      rw [sq,← exp_add,add_halves],sqrt_sq (exp_pos _).le]
  have h := abs_exp_sub_one_sub_id_le (x:=u/2) (by
    rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]
    linarith)
  have hsq := pow_le_pow_left₀ (abs_nonneg _) hu 2
  rw [sq_abs] at hsq
  rw [hs,show 2*(√p*exp (u/2)-√p)-v =
    2*√p*(exp (u/2)-1-u/2)+(√p*u-v) by ring,add_mul t t]
  refine (abs_add_le _ _).trans (add_le_add ?_ hv)
  rw [abs_mul,abs_of_nonneg (by positivity : 0 ≤ 2*√p)]
  refine (mul_le_mul_of_nonneg_left h (by positivity)).trans ?_
  nlinarith only [mul_le_mul_of_nonneg_left hsq (sqrt_nonneg p),
    mul_le_mul_of_nonneg_right hlim hr.le,mul_nonneg (sqrt_nonneg p) (sq_nonneg u)]

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}
    {p : X → ℝ} {Q : Set (X → ℝ)} {v u : (X → ℝ) → X → ℝ}

/-- The common pointwise log expansion and the trial-by-trial density
gap give both analytic inputs to PointwiseTangent.gaussian. -/
theorem from_log_gap (hp : ∀ x, 0 ≤ p x)
    {δ : ℝ} (hδ : 0 < δ) {W : X → ℝ} (hw : Integrable W μ)
    (hg : ∀ r : ℝ, 0 < r → r ≤ δ → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
      ∀ᵐ x ∂μ, q x = p x * exp (u q x) ∧ q x - p x - p x*u q x ≤ W x * r ^ 2)
    (ht : ∀ᵐ x ∂μ, ∃ K : ℝ, 0 < K ∧ ∀ t : ℝ, 0 < t → ∃ b : ℝ, 0 < b ∧
      ∀ r : ℝ, 0 < r → r ≤ b → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
        q x = p x * exp (u q x) ∧ |u q x| ≤ K*r ∧ |√(p x)*u q x-v q x| ≤ t*r) :
    PointwiseTangent μ p Q v ∧ RootBound μ p Q := by
  refine ⟨?_,δ,W,hδ,hw,fun r hr hrδ q hq hd ↦
    (hg r hr hrδ q hq hd).mono fun x hx ↦ (root_gap (hp x) hx.1).trans hx.2⟩
  filter_upwards [ht] with x hx
  obtain ⟨K,hK,hx⟩ := hx
  intro ε hε
  let t := √ε/2
  have ht' : 0 < t := by unfold t; positivity
  obtain ⟨b,hb,hlin⟩ := hx t ht'
  refine ⟨min b (min (1/K) (t/(1+√(p x)*K^2))),by positivity,?_⟩
  intro r hr hrb q hq hd
  obtain ⟨hrb,hr'⟩ := le_min_iff.mp hrb
  obtain ⟨hrk,hrt⟩ := le_min_iff.mp hr'
  obtain ⟨he,hu,hv⟩ := hlin r hr hrb q hq hd
  have h1 : K*r ≤ 1 := by rw [mul_comm]; exact (le_div_iff₀ hK).mp hrk
  have h2 : √(p x)*K^2*r ≤ t := by
    have h := (le_div_iff₀ (by positivity : 0 < 1+√(p x)*K^2)).mp hrt
    nlinarith only [h,hr]
  have h := pow_le_pow_left₀ (abs_nonneg _) (root_error (hp x) he hr hu h1 h2 hv) 2
  rw [sq_abs,show t+t = √ε by unfold t; ring,mul_pow,sq_sqrt hε.le] at h
  exact h

end Asymptotics.Intrinsic
end
