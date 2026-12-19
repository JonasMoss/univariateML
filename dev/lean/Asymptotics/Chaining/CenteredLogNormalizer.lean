module

public import Asymptotics.Chaining.Shell
public import Asymptotics.Singular.SkewNormalExpectation
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-! # Local log normalizers on a feasible face

The quadratic expansion of the exponential integral on a feasible set
needs only a derivative within that set at the origin and integrable
envelopes. For a centered increment the logarithm preserves this expansion.

## Deviations

The score may have a one-sided derivative interpretation. We require
a common integrable bound for the exponential Taylor remainder.
-/

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open Asymptotics.Chaining
open Asymptotics.Singular.SkewNormal
  (expQuotient expQuotient_continuousAt expQuotient_bound expQuotient_identity)
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

private theorem quotient_measurable : Measurable expQuotient := by
  unfold expQuotient
  exact Measurable.ite (measurableSet_singleton 0) measurable_const
    (((continuous_exp.measurable.sub_const 1).sub measurable_id).div (measurable_id.pow_const 2))

variable {d : ℕ} {T : Type*} [MeasurableSpace T] {ν : Measure T} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Exponential integral expansion before imposing a normalization condition. -/
theorem exp_integral_expansion_within (C : Set V) (ℓ : T → V → ℝ)
    (S : T → V) (J : V →L[ℝ] V) {ρ : ℝ} (hρ : 0 < ρ)
    (hzero : ∀ x, ℓ x 0 = 0)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hder : ∀ᵐ x ∂ν, HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x)) C 0)
    (hscore : Measurable S)
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBint : Integrable B ν)
    (henv : ∀ x, ‖S x‖ ≤ B x)
    (hcontrast : ∀ h ∈ C, ‖h‖ ≤ ρ → ∀ x, |ℓ x h| ≤ B x * ‖h‖)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, h ∈ C → ‖h‖ ≤ ρ → ∀ x : T,
      ((1 + exp (ℓ x h)) / 2) * (B x)^2 + (B x)^2 / 2 ≤ D x)
    (hprojection : ∀ h : V, MemLp (fun x ↦ ⟪S x,h⟫) 2 ν)
    (hsecond : ∀ h : V, (∫ x, ⟪S x,h⟫^2 ∂ν) = ⟪J h,h⟫) :
    ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ h ∈ C, ‖h‖ ≤ ρ → ‖h‖ < δ →
      |(∫ x, exp (ℓ x h) ∂ν) - 1 - (∫ x, ℓ x h ∂ν) - ⟪J h,h⟫ / 2| ≤ ε * ‖h‖^2 := by
  let Δ (h : V) (x : T) := ℓ x h
  let X (h : V) (x : T) := Δ h x / ‖h‖
  let Y (h : V) (x : T) := ⟪S x,h⟫ / ‖h‖
  let Q (h : V) (x : T) := expQuotient (Δ h x)*X h x^2 - Y h x^2/2
  have hΔ (h : V) (hc : h∈C) (hh : ‖h‖ ≤ ρ) (x : T) : |Δ h x| ≤ B x*‖h‖ :=
    hcontrast h hc hh x
  have hS (h : V) (x : T) : |⟪S x,h⟫| ≤ B x*‖h‖ := by
    rw [← Real.norm_eq_abs]
    exact (norm_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right
      (henv x) (norm_nonneg _))
  have hX (h : V) (hc : h∈C) (hh : ‖h‖ ≤ ρ) (x : T) : |X h x| ≤ B x := by
    by_cases h0 : h = 0
    · simp [h0,X,hB]
    · dsimp only [X]
      rw [abs_div,abs_of_nonneg (norm_nonneg h)]
      exact (div_le_iff₀ (norm_pos_iff.mpr h0)).mpr (hΔ h hc hh x)
  have hY (h : V) (x : T) : |Y h x| ≤ B x := by
    by_cases h0 : h = 0
    · simp [h0,Y,hB]
    · dsimp only [Y]
      rw [abs_div,abs_of_nonneg (norm_nonneg h)]
      exact (div_le_iff₀ (norm_pos_iff.mpr h0)).mpr (hS h x)
  have hΔm (h : V) : Measurable (Δ h) := hℓ _
  have hXm (h : V) : Measurable (X h) := (hΔm h).div_const _
  have hYm (h : V) : Measurable (Y h) := (hscore.inner_const (𝕜 := ℝ)).div_const _
  have hQm (h : V) : Measurable (Q h) := ((quotient_measurable.comp (hΔm h)).mul
    ((hXm h).pow_const 2)).sub ((hYm h).pow_const 2 |>.div_const 2)
  have hevent : ∀ᶠ h : V in 𝓝[C] 0, ‖h‖ ≤ ρ := by
    apply nhdsWithin_le_nhds
    filter_upwards [Metric.ball_mem_nhds (0:V) hρ] with h hh
    exact (by simpa [Metric.mem_ball] using hh : ‖h‖ < ρ).le
  have hmem : ∀ᶠ h : V in 𝓝[C] 0, h∈C := self_mem_nhdsWithin
  have hDelta0 (x : T) (hd : HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x)) C 0) :
      Tendsto (fun h : V ↦ Δ h x) (𝓝[C] 0) (𝓝 0) := by
    simpa only [Δ, hzero] using hd.continuousWithinAt.tendsto
  have hdiff (x : T) (hd : HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x)) C 0) :
      Tendsto (fun h : V ↦ X h x - Y h x) (𝓝[C] 0) (𝓝 0) := by
    have ho := hd.isLittleO
    apply Metric.tendsto_nhds.mpr
    intro ε he
    filter_upwards [ho.bound (show 0 < ε/2 by positivity)] with h hh
    by_cases h0 : h = 0
    · simp [h0,X,Y,he]
    · have hnorm := norm_pos_iff.mpr h0
      rw [Real.dist_eq,sub_zero]
      change |Δ h x/‖h‖-⟪S x,h⟫/‖h‖| < ε
      rw [← sub_div,abs_div,abs_of_pos hnorm]
      apply (div_lt_iff₀ hnorm).mpr
      have hh' : |Δ h x-⟪S x,h⟫| ≤ ε/2*‖h‖ := by
        simpa [Δ,hzero,Real.norm_eq_abs] using hh
      exact hh'.trans_lt (mul_lt_mul_of_pos_right (by linarith) hnorm)
  have hQlim (x : T) (hd : HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x)) C 0) :
      Tendsto (fun h : V ↦ Q h x) (𝓝[C] 0) (𝓝 0) := by
    have hq := expQuotient_continuousAt.tendsto.comp (hDelta0 x hd)
    have hq' : Tendsto (fun h : V ↦ expQuotient (Δ h x)-1/2) (𝓝[C] 0) (𝓝 0) := by
      have hh := hq.sub (tendsto_const_nhds (x := (1/2:ℝ)))
      simpa [Function.comp_def,expQuotient] using hh
    have hbound := (hq'.abs.mul_const ((B x)^2)).add ((hdiff x hd).abs.mul_const (B x))
    have ht : Tendsto (fun h : V ↦ |expQuotient (Δ h x)-1/2| * (B x)^2 +
        |X h x-Y h x| * B x) (𝓝[C] 0) (𝓝 0) := by simpa using hbound
    apply Metric.tendsto_nhds.mpr
    intro ε he
    filter_upwards [hmem,hevent,ht.eventually (Iio_mem_nhds he)] with h hc hh hsmall
    rw [Real.dist_eq,sub_zero]
    have hx := hX h hc hh x
    have hy := hY h x
    calc
      |Q h x| = |(expQuotient (Δ h x)-1/2)*X h x^2 +
          (X h x-Y h x)*(X h x+Y h x)/2| := by unfold Q; congr 1; ring
      _ ≤ |expQuotient (Δ h x)-1/2| * (B x)^2 + |X h x-Y h x| * B x := by
        refine (abs_add_le _ _).trans ?_
        have heq : |(X h x-Y h x)*(X h x+Y h x)/2| =
            |X h x-Y h x| * |X h x+Y h x| /2 := by
          rw [abs_div,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
        rw [abs_mul,abs_pow,heq]
        have hs : |X h x+Y h x| ≤ 2*B x := (abs_add_le _ _).trans (by linarith)
        have ha := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hx 2)
          (abs_nonneg (expQuotient (Δ h x)-1/2))
        have hb := mul_le_mul_of_nonneg_left hs (abs_nonneg (X h x-Y h x))
        linarith
      _ < ε := hsmall
  have hQbound (h : V) (hc : h∈C) (hh : ‖h‖ ≤ ρ) (x : T) : ‖Q h x‖ ≤ D x := by
    have hx := hX h hc hh x
    have hy := hY h x
    have hq := expQuotient_bound (Δ h x)
    rw [Real.norm_eq_abs]
    unfold Q
    calc
      _ ≤ |expQuotient (Δ h x)*X h x^2| + |Y h x^2/2| := abs_sub _ _
      _ ≤ ((1+exp (Δ h x))/2)*(B x)^2+(B x)^2/2 := by
        have heq : |Y h x^2/2| = |Y h x| ^ 2/2 := by
          rw [abs_div,abs_pow,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
        rw [abs_mul,abs_pow,heq]
        exact add_le_add (mul_le_mul hq (pow_le_pow_left₀ (abs_nonneg _) hx 2)
          (by positivity) (by positivity)) (div_le_div_of_nonneg_right
            (pow_le_pow_left₀ (abs_nonneg _) hy 2) (by norm_num))
      _ ≤ D x := hD h hc hh x
  have hlimit : Tendsto (fun h : V ↦ ∫ x, Q h x ∂ν) (𝓝[C] 0) (𝓝 0) := by
    have hl := tendsto_integral_filter_of_dominated_convergence (μ := ν)
      (F := Q) (f := fun _ ↦ (0:ℝ)) D
      (Eventually.of_forall fun h ↦ (hQm h).aestronglyMeasurable)
      ((hmem.and hevent).mono fun h hh ↦ ae_of_all _ (hQbound h hh.1 hh.2))
      hDint (hder.mono hQlim)
    simpa using hl
  intro ε he
  have hev := hlimit.eventually (Metric.ball_mem_nhds 0 he)
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhdsWithin_iff.mp hev
  refine ⟨δ,hδ,?_⟩
  intro h hc hh hh'
  by_cases h0 : h = 0
  · simp [h0,hzero]
  have hn : 0 < ‖h‖ := norm_pos_iff.mpr h0
  have hqsmall : |∫ x, Q h x ∂ν| < ε := by
    have hmem := hsmall ⟨Metric.mem_ball.mpr (by simpa using hh'),hc⟩
    simpa [Metric.mem_ball,Real.dist_eq] using hmem
  have hΔint : Integrable (Δ h) ν :=
    (hBint.mul_const ‖h‖).mono' (hΔm h).aestronglyMeasurable (ae_of_all _ fun x ↦ by
      simpa [Real.norm_eq_abs] using hΔ h hc hh x)
  have hYint : Integrable (fun x ↦ Y h x^2) ν := by
    have hi : MemLp (Y h) 2 ν := by
      simpa only [Y,div_eq_mul_inv] using (hprojection h).mul_const ‖h‖⁻¹
    exact (memLp_two_iff_integrable_sq (hYm h).aestronglyMeasurable).mp hi
  have hqeq (x : T) : expQuotient (Δ h x)*X h x^2 =
      (exp (Δ h x)-1-Δ h x)/‖h‖^2 := by
    dsimp only [X]
    rw [div_pow,← mul_div_assoc,expQuotient_identity]
  have hEint : Integrable (fun x ↦ exp (Δ h x)) ν := by
    have hQi : Integrable (Q h) ν := hDint.mono' (hQm h).aestronglyMeasurable
      (ae_of_all _ (hQbound h hc hh))
    refine ((((hQi.add (hYint.div_const 2)).mul_const (‖h‖^2)).add
      (integrable_const (1 : ℝ))).add hΔint).congr ?_
    refine ae_of_all _ fun x ↦ ?_
    simp only [Pi.add_apply, Q, hqeq, sub_add_cancel,
      div_mul_cancel₀ _ (sq_pos_of_pos hn).ne']
    ring
  have hQeq : (∫ x, Q h x ∂ν) =
      ((∫ x, exp (Δ h x) ∂ν)-1-(∫ x, Δ h x ∂ν)-⟪J h,h⟫/2)/‖h‖^2 := by
    unfold Q
    simp_rw [hqeq]
    have hsub : Integrable (fun x ↦ exp (Δ h x)-1) ν := hEint.sub (integrable_const _)
    have hsub2 : Integrable (fun x ↦ exp (Δ h x)-1-Δ h x) ν := hsub.sub hΔint
    rw [integral_sub (hsub2.div_const (‖h‖^2)) (hYint.div_const 2),
      integral_div,integral_sub hsub hΔint,integral_sub hEint (integrable_const (1:ℝ))]
    rw [integral_const]
    simp only [Measure.real, measure_univ, ENNReal.toReal_one, smul_eq_mul, one_mul]
    unfold Y
    simp_rw [div_pow]
    rw [integral_div, integral_div, hsecond]
    ring
  rw [hQeq, abs_div, abs_of_nonneg (sq_nonneg ‖h‖)] at hqsmall
  exact ((div_lt_iff₀ (sq_pos_of_pos hn)).mp hqsmall).le

/-- Centering makes the first-order term vanish. The log normalizer
has the same second-order term as the exponential integral. -/
theorem centered_log_normalizer (C : Set V) (ℓ : T → V → ℝ)
    (S : T → V) (J : V →L[ℝ] V) {ρ : ℝ} (hρ : 0 < ρ)
    (hzero : ∀ x, ℓ x 0 = 0)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hder : ∀ᵐ x ∂ν, HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x)) C 0)
    (hscore : Measurable S)
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBint : Integrable B ν)
    (henv : ∀ x, ‖S x‖ ≤ B x)
    (hcontrast : ∀ h ∈ C, ‖h‖ ≤ ρ → ∀ x, |ℓ x h| ≤ B x * ‖h‖)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, h ∈ C → ‖h‖ ≤ ρ → ∀ x : T,
      ((1 + exp (ℓ x h)) / 2) * (B x)^2 + (B x)^2 / 2 ≤ D x)
    (hcenter : ∀ h : V, h ∈ C → ‖h‖ ≤ ρ → (∫ x, ℓ x h ∂ν) = 0)
    (hprojection : ∀ h : V, MemLp (fun x ↦ ⟪S x,h⟫) 2 ν)
    (hsecond : ∀ h : V, (∫ x, ⟪S x,h⟫^2 ∂ν) = ⟪J h,h⟫) :
    ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ h ∈ C, ‖h‖ < δ →
      |log (∫ x, exp (ℓ x h) ∂ν) - ⟪J h,h⟫ / 2| ≤ ε * ‖h‖^2 := by
  intro ε he
  obtain ⟨δ, hd, hq⟩ := exp_integral_expansion_within C ℓ S J hρ hzero hℓ hder hscore
    B D hB hBint henv hcontrast hDint hD hprojection hsecond (ε / 2) (half_pos he)
  let K := ε / 2 + ‖J‖ / 2
  have hk : 0 < K := by unfold K; positivity
  have hl : HasDerivAt (fun x : ℝ ↦ log (1 + x)) 1 0 := by
    simpa using (((hasDerivAt_id' (0 : ℝ)).const_add 1).log (by norm_num : (1 : ℝ) + 0 ≠ 0))
  obtain ⟨η, hη, het⟩ := Metric.mem_nhds_iff.mp
    (hl.isLittleO.bound (show 0 < ε / 2 / K by positivity))
  have ht : Tendsto (fun h : V ↦ K * ‖h‖^2) (𝓝 0) (𝓝 0) := by
    simpa using! (continuousAt_const (y := K) (x := (0 : V))).mul
      (continuousAt_id.norm.pow 2) |>.tendsto
  obtain ⟨r, hr, hrt⟩ := Metric.mem_nhds_iff.mp (ht.eventually (gt_mem_nhds hη))
  refine ⟨min ρ (min δ r), lt_min hρ (lt_min hd hr), fun h hc hh ↦ ?_⟩
  obtain ⟨ha, hb⟩ := lt_min_iff.mp hh
  obtain ⟨hd', hr'⟩ := lt_min_iff.mp hb
  have hq' := hq h hc ha.le hd'
  rw [hcenter h hc ha.le, sub_zero] at hq'
  let t := (∫ x, exp (ℓ x h) ∂ν) - 1
  have ht' : |t| ≤ K * ‖h‖^2 := by
    have hi : |⟪J h,h⟫| ≤ ‖J‖ * ‖h‖^2 := by
      rw [← Real.norm_eq_abs, sq, ← mul_assoc]
      exact (norm_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right
        (J.le_opNorm h) (norm_nonneg h))
    calc
      _ ≤ |t - ⟪J h,h⟫ / 2| + |⟪J h,h⟫ / 2| := by
        simpa using abs_sub_le t (⟪J h,h⟫ / 2) 0
      _ ≤ K * ‖h‖^2 := by
        rw [abs_div, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
        dsimp only [K, t]
        linarith
  have hsmall : |t| < η :=
    ht'.trans_lt (hrt (Metric.mem_ball.mpr (by simpa using hr')))
  have hlog : |log (1 + t) - t| ≤ ε / 2 / K * |t| := by
    have hb' : t ∈ Metric.ball (0 : ℝ) η := by simpa [Metric.mem_ball, Real.dist_eq] using hsmall
    simpa [Real.norm_eq_abs] using het hb'
  have hlog' := hlog.trans (mul_le_mul_of_nonneg_left ht' (by positivity))
  rw [← mul_assoc, div_mul_cancel₀ _ hk.ne'] at hlog'
  change |t - ⟪J h,h⟫ / 2| ≤ _ at hq'
  rw [show 1 + t = (∫ x, exp (ℓ x h) ∂ν) by unfold t; ring] at hlog'
  exact (abs_sub_le _ t _).trans (by linarith)

end Asymptotics.Chaining
end
