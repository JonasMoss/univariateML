module

public import Asymptotics.Families.GenBetaGammaResidual
public import Asymptotics.Basic.Empirical
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # A uniform bound for the nonlinear empirical term at the gamma face

Two sample moments determine the fluctuation through quadratic order.
A sixth moment controls the remainder uniformly over the small half-ball.

## Deviations

The computation starts from the gamma law of the log-transformed data.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem IIDSample.empiricalMean_highProbability {X : Type*} [MeasurableSpace X]
    {ν : Measure X} (s : IIDSample P ν) {f : X → ℝ} (hm : Measurable f)
    (hi : Integrable f ν) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in Face.highProbability P,
      |empiricalMean s f i.1 i.2 - ∫ x, f x ∂ν| < ε := by
  have ht : TendstoInMeasure P (empiricalMean s f) atTop (fun _ ↦ ∫ x, f x ∂ν) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦
      ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        hm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n : ℝ)⁻¹)).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae hm hi)
  simpa only [Face.highProbability_iff, not_lt, Real.norm_eq_abs] using
    tendstoInMeasure_iff_norm.mp ht ε he

namespace GenBetaGamma
noncomputable section
open GenBetaGammaScore (V integrable_pow)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

omit [IsProbabilityMeasure P] in
private theorem empirical_tail (s : IIDSample P μ) (n : ℕ) (ω : Ω)
    (hu : h ∈ space) (hh : ‖h‖ ≤ 1) :
    |empiricalMean s (fun y ↦ rem q y h) n ω -
      a₂ h * empiricalMean s (fun y ↦ y ^ 2) n ω -
      a₄ q h * empiricalMean s (fun y ↦ y ^ 4) n ω| ≤
      radiusFactor q * ‖h‖ ^ 3 * empiricalMean s (fun y ↦ y ^ 6) n ω := by
  let z (i : ℕ) := s.obs i ω
  let v (i : ℕ) := rem q (z i) h - a₂ h * (z i)^2 - a₄ q h * (z i)^4
  have ht : |∑ i ∈ Finset.range n, v i| ≤
      ∑ i ∈ Finset.range n, radiusFactor q * ‖h‖ ^ 3 * (z i) ^ 6 :=
    (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦ rem_tail q (z i) hu hh)
  have ha := mul_le_mul_of_nonneg_left ht (show 0 ≤ (n : ℝ)⁻¹ by positivity)
  rw [← abs_of_nonneg (show 0 ≤ (n : ℝ)⁻¹ by positivity), ← abs_mul] at ha
  simp only [v, z, Finset.sum_sub_distrib, ← Finset.mul_sum, abs_inv, Nat.abs_cast] at ha
  simp only [empiricalMean, smul_eq_mul]
  convert ha using 1
  · congr 1
    ring
  · ring

private theorem integral_tail (hq : 0 < q) (hr : 0 < r) (hu : h ∈ space) (hh : ‖h‖ ≤ 1) :
    |(∫ y, rem q y h ∂μ) - a₂ h * (∫ y, y ^ 2 ∂μ) - a₄ q h * (∫ y, y ^ 4 ∂μ)| ≤
      radiusFactor q * ‖h‖ ^ 3 * (∫ y, y ^ 6 ∂μ) := by
  have ht : ‖∫ y, rem q y h - a₂ h * y^2 - a₄ q h * y^4 ∂μ‖ ≤
      ∫ y, radiusFactor q * ‖h‖ ^ 3 * y^6 ∂μ :=
    norm_integral_le_of_norm_le ((integrable_pow hq hr 6).const_mul _)
      (ae_of_all _ fun y ↦ by rw [Real.norm_eq_abs]; exact rem_tail q y hu hh)
  have hi := rem_int hq hr hu hh
  have h₂ := (integrable_pow hq hr 2).const_mul (a₂ h)
  have h₄ := (integrable_pow hq hr 4).const_mul (a₄ q h)
  have hsub : Integrable (fun y ↦ rem q y h - a₂ h * y ^ 2) μ := hi.sub h₂
  rwa [integral_sub hsub h₄, integral_sub hi h₂, integral_const_mul,
    integral_const_mul, integral_const_mul, Real.norm_eq_abs] at ht

private theorem combine {x y b d m₂ t₂ m₄ t₄ c f : ℝ}
    (hx : |x - b * m₂ - d * m₄| ≤ c) (hy : |y - b * t₂ - d * t₄| ≤ f) :
    |x - y| ≤ c + f + |b| * |m₂ - t₂| + |d| * |m₄ - t₄| := by
  rw [← abs_mul, ← abs_mul]
  obtain ⟨hx₁, hx₂⟩ := abs_le.mp hx
  obtain ⟨hy₁, hy₂⟩ := abs_le.mp hy
  exact abs_le.mpr ⟨by linarith [neg_le_abs (b * (m₂ - t₂)), neg_le_abs (d * (m₄ - t₄))],
    by linarith [le_abs_self (b * (m₂ - t₂)), le_abs_self (d * (m₄ - t₄))]⟩

theorem stochastic (hq : 0 < q) (hr : 0 < r) (s : IIDSample P μ)
    (ε : ℝ) (he : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in Face.highProbability P, ∀ h ∈ space, ‖h‖ ≤ δ →
      |empiricalMean s (fun y ↦ rem q y h) i.1 i.2 - ∫ y, rem q y h ∂μ| ≤ ε * ‖h‖^2 := by
  let R := radiusFactor q
  have hR : 0 < R := factor_pos q
  let M := ∫ y, y ^ 6 ∂μ
  let K := 2 * |M| + 1
  have hK : 0 < K := by unfold K; positivity
  let η := ε / 2 / (1 + R)
  have hη : 0 < η := by unfold η; positivity
  refine ⟨min 1 (ε / 2 / (R * K)), by positivity, ?_⟩
  filter_upwards [s.empiricalMean_highProbability (by fun_prop) (integrable_pow hq hr 2) hη,
    s.empiricalMean_highProbability (by fun_prop) (integrable_pow hq hr 4) hη,
    s.empiricalMean_highProbability (by fun_prop) (integrable_pow hq hr 6) one_pos]
    with i hi₂ hi₄ hi₆ h hu hh
  obtain ⟨h₁, hδ⟩ := le_min_iff.mp hh
  have h₆ : empiricalMean s (fun y ↦ y ^ 6) i.1 i.2 + M ≤ K := by
    unfold K M
    linarith [(abs_lt.mp hi₆).2, le_abs_self (∫ y, y ^ 6 ∂μ)]
  refine (combine (empirical_tail s i.1 i.2 hu h₁) (integral_tail hq hr hu h₁)).trans ?_
  rw [← mul_add]
  refine (add_le_add (add_le_add
    (mul_le_mul_of_nonneg_left h₆ (mul_nonneg hR.le (by positivity)))
    (mul_le_mul (a₂_bound h) hi₂.le (abs_nonneg _) (sq_nonneg _)))
    (mul_le_mul (a₄_bound q h₁) hi₄.le (abs_nonneg _)
      (by change 0 ≤ R * ‖h‖^2; positivity))).trans ?_
  have hsmall := mul_le_mul_of_nonneg_right
    ((le_div_iff₀ (mul_pos hR hK)).mp hδ) (sq_nonneg ‖h‖)
  have hlin := congrArg (fun x : ℝ ↦ x * ‖h‖^2)
    (show η * (1 + R) = ε / 2 from div_mul_cancel₀ _ (by positivity))
  change R * ‖h‖^3 * K + ‖h‖^2 * η + R * ‖h‖^2 * η ≤ ε * ‖h‖^2
  linarith

end
end GenBetaGamma
end Asymptotics
end
