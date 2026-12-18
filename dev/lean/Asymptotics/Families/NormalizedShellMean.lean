module

public import Asymptotics.Chaining.Shell
public import Asymptotics.Singular.SkewNormalExpectation
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open Asymptotics.Chaining
open Asymptotics.Singular.SkewNormal (expQuotient expQuotient_continuousAt expQuotient_bound expQuotient_identity)
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

private theorem quotient_measurable : Measurable expQuotient := by
  unfold expQuotient
  exact Measurable.ite (measurableSet_singleton 0) measurable_const
    (((continuous_exp.measurable.sub_const 1).sub measurable_id).div (measurable_id.pow_const 2))

variable {d : ℕ} {T : Type*} [MeasurableSpace T] {ν : Measure T} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- The population quadratic expansion follows from normalization and C1
score domination, without differentiating the moving-join Hessian.
The density-ratio-square bound is required only for the Taylor integral,
not for the empirical-process shell. -/
theorem normalized_mean_expansion (truth : V) (ℓ : T → V → ℝ)
    (S : T → V → V) (J : V →L[ℝ] V) {ρ : ℝ} (hρ : 0 < ρ)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hder : ∀ x q, q ∈ Metric.closedBall truth ρ →
      HasFDerivAt (ℓ x) (innerSL ℝ (S x q)) q)
    (hscore : Measurable (fun x ↦ S x truth))
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBint : Integrable B ν)
    (henv : ∀ x q, q ∈ Metric.closedBall truth ρ → ‖S x q‖ ≤ B x)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, ‖h‖ ≤ ρ → ∀ x : T,
      ((1+exp (ℓ x (truth+h)-ℓ x truth))/2)*(B x)^2+(B x)^2/2 ≤ D x)
    (hnormal : ∀ h : V, ‖h‖ ≤ ρ → (∫ x, exp (ℓ x (truth+h)-ℓ x truth) ∂ν) = 1)
    (hprojection : ∀ h : V, MemLp (fun x ↦ ⟪S x truth,h⟫) 2 ν)
    (hmean : ∀ h : V, (∫ x, ⟪S x truth,h⟫ ∂ν) = 0)
    (hsecond : ∀ h : V, (∫ x, ⟪S x truth,h⟫^2 ∂ν) = ⟪J h,h⟫) :
    ∀ ε > (0:ℝ), ∃ δ > (0:ℝ), ∀ h : V, ‖h‖ ≤ ρ → ‖h‖ < δ →
      |(∫ x, shellResidual ℓ (fun x ↦ S x truth) truth h x ∂ν) +
        ⟪J h,h⟫/2| ≤ ε*‖h‖^2 := by
  let score := fun x ↦ S x truth
  let Δ (h : V) (x : T) := ℓ x (truth+h)-ℓ x truth
  let X (h : V) (x : T) := Δ h x / ‖h‖
  let Y (h : V) (x : T) := ⟪score x,h⟫ / ‖h‖
  let Q (h : V) (x : T) := expQuotient (Δ h x)*X h x^2 - Y h x^2/2
  have hθ (h : V) (hh : ‖h‖ ≤ ρ) : truth+h ∈ Metric.closedBall truth ρ := by
    rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
  have hΔ (h : V) (hh : ‖h‖ ≤ ρ) (x : T) : |Δ h x| ≤ B x*‖h‖ :=
    by
      have he := (convex_closedBall truth ρ).norm_image_sub_le_of_norm_hasFDerivWithin_le
        (fun p hp ↦ (hder x p hp).hasFDerivWithinAt)
        (fun p hp ↦ by rw [innerSL_apply_norm]; exact henv x p hp) (Metric.mem_closedBall_self hρ.le) (hθ h hh)
      simpa [Δ,Real.norm_eq_abs,add_sub_cancel_left] using he
  have hS (h : V) (x : T) : |⟪score x,h⟫| ≤ B x*‖h‖ := by
    rw [← Real.norm_eq_abs]
    exact (norm_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right
      (henv x truth (Metric.mem_closedBall_self hρ.le)) (norm_nonneg _))
  have hX (h : V) (hh : ‖h‖ ≤ ρ) (x : T) : |X h x| ≤ B x := by
    by_cases h0 : h = 0
    · simp [h0,X,hB]
    · dsimp only [X]
      rw [abs_div,abs_of_nonneg (norm_nonneg h)]
      exact (div_le_iff₀ (norm_pos_iff.mpr h0)).mpr (hΔ h hh x)
  have hY (h : V) (x : T) : |Y h x| ≤ B x := by
    by_cases h0 : h = 0
    · simp [h0,Y,hB]
    · dsimp only [Y]
      rw [abs_div,abs_of_nonneg (norm_nonneg h)]
      exact (div_le_iff₀ (norm_pos_iff.mpr h0)).mpr (hS h x)
  have hΔm (h : V) : Measurable (Δ h) := (hℓ _).sub (hℓ _)
  have hXm (h : V) : Measurable (X h) := (hΔm h).div_const _
  have hYm (h : V) : Measurable (Y h) := (hscore.inner_const (𝕜 := ℝ)).div_const _
  have hQm (h : V) : Measurable (Q h) := ((quotient_measurable.comp (hΔm h)).mul
    ((hXm h).pow_const 2)).sub ((hYm h).pow_const 2 |>.div_const 2)
  have hevent : ∀ᶠ h : V in 𝓝 0, ‖h‖ ≤ ρ := by
    filter_upwards [Metric.ball_mem_nhds (0:V) hρ] with h hh
    exact (by simpa [Metric.mem_ball] using hh : ‖h‖ < ρ).le
  have hDelta0 (x : T) : Tendsto (fun h : V ↦ Δ h x) (𝓝 0) (𝓝 0) := by
    have hd := (hder x truth (Metric.mem_closedBall_self hρ.le)).continuousAt
    have hm : ContinuousAt (fun h : V ↦ truth+h) 0 := (continuous_const.add continuous_id).continuousAt
    have hc := ContinuousAt.comp (f := fun h : V ↦ truth+h) (x := (0:V))
      (show ContinuousAt (ℓ x) (truth+0) by simpa using hd) hm
    have he := hc.tendsto.sub (tendsto_const_nhds (x := ℓ x truth))
    simpa [Δ] using he
  have hdiff (x : T) : Tendsto (fun h : V ↦ X h x-Y h x) (𝓝 0) (𝓝 0) := by
    have hd := hder x truth (Metric.mem_closedBall_self hρ.le)
    have ho := hasFDerivAt_iff_isLittleO_nhds_zero.mp hd
    apply Metric.tendsto_nhds.mpr
    intro ε he
    filter_upwards [ho.bound (show 0 < ε/2 by positivity)] with h hh
    by_cases h0 : h = 0
    · simp [h0,X,Y,he]
    · have hnorm := norm_pos_iff.mpr h0
      rw [Real.dist_eq,sub_zero]
      change |Δ h x/‖h‖-⟪score x,h⟫/‖h‖| < ε
      rw [← sub_div,abs_div,abs_of_pos hnorm]
      apply (div_lt_iff₀ hnorm).mpr
      have hh' : |Δ h x-⟪score x,h⟫| ≤ ε/2*‖h‖ := by
        simpa [Δ,Real.norm_eq_abs] using hh
      exact hh'.trans_lt (mul_lt_mul_of_pos_right (by linarith) hnorm)
  have hQlim (x : T) : Tendsto (fun h : V ↦ Q h x) (𝓝 0) (𝓝 0) := by
    have hq := expQuotient_continuousAt.tendsto.comp (hDelta0 x)
    have hq' : Tendsto (fun h : V ↦ expQuotient (Δ h x)-1/2) (𝓝 0) (𝓝 0) := by
      have hh := hq.sub (tendsto_const_nhds (x := (1/2:ℝ)))
      simpa [Function.comp_def,expQuotient] using hh
    have hbound := (hq'.abs.mul_const ((B x)^2)).add ((hdiff x).abs.mul_const (B x))
    have ht : Tendsto (fun h : V ↦ |expQuotient (Δ h x)-1/2| * (B x)^2 +
        |X h x-Y h x| * B x) (𝓝 0) (𝓝 0) := by simpa using hbound
    apply Metric.tendsto_nhds.mpr
    intro ε he
    filter_upwards [hevent,ht.eventually (Iio_mem_nhds he)] with h hh hsmall
    rw [Real.dist_eq,sub_zero]
    have hx := hX h hh x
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
  have hQbound (h : V) (hh : ‖h‖ ≤ ρ) (x : T) : ‖Q h x‖ ≤ D x := by
    have hx := hX h hh x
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
      _ ≤ D x := hD h hh x
  have hlimit : Tendsto (fun h : V ↦ ∫ x, Q h x ∂ν) (𝓝 0) (𝓝 0) := by
    have hl := tendsto_integral_filter_of_dominated_convergence (μ := ν)
      (F := Q) (f := fun _ ↦ (0:ℝ)) D
      (Eventually.of_forall fun h ↦ (hQm h).aestronglyMeasurable)
      (hevent.mono fun h hh ↦ ae_of_all _ (hQbound h hh))
      hDint (ae_of_all _ hQlim)
    simpa using hl
  intro ε he
  have hev := hlimit.eventually (Metric.ball_mem_nhds 0 he)
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp hev
  refine ⟨δ,hδ,?_⟩
  intro h hh hh'
  by_cases h0 : h = 0
  · simp [h0,shellResidual]
  have hn : 0 < ‖h‖ := norm_pos_iff.mpr h0
  have hqsmall : |∫ x, Q h x ∂ν| < ε := by
    have hmem := hsmall (Metric.mem_ball.mpr (by simpa using hh'))
    simpa [Metric.mem_ball,Real.dist_eq] using hmem
  have hΔint : Integrable (Δ h) ν :=
    (hBint.mul_const ‖h‖).mono' (hΔm h).aestronglyMeasurable (ae_of_all _ fun x ↦ by
      simpa [Real.norm_eq_abs] using hΔ h hh x)
  have hEint : Integrable (fun x ↦ exp (Δ h x)) ν := by
    by_contra hn
    have he := hnormal h hh
    change (∫ x, exp (Δ h x) ∂ν) = 1 at he
    rw [integral_undef hn] at he
    norm_num at he
  have hYint : Integrable (fun x ↦ Y h x^2) ν := by
    have hi : MemLp (Y h) 2 ν := by
      simpa only [Y,div_eq_mul_inv] using (hprojection h).mul_const ‖h‖⁻¹
    exact (memLp_two_iff_integrable_sq (hYm h).aestronglyMeasurable).mp hi
  have hqeq (x : T) : expQuotient (Δ h x)*X h x^2 =
      (exp (Δ h x)-1-Δ h x)/‖h‖^2 := by
    dsimp only [X]
    rw [div_pow,← mul_div_assoc,expQuotient_identity]
  have hQeq : (∫ x, Q h x ∂ν) =
      (-(∫ x, Δ h x ∂ν)-⟪J h,h⟫/2)/‖h‖^2 := by
    unfold Q
    simp_rw [hqeq]
    have hsub : Integrable (fun x ↦ exp (Δ h x)-1) ν := hEint.sub (integrable_const _)
    have hsub2 : Integrable (fun x ↦ exp (Δ h x)-1-Δ h x) ν := hsub.sub hΔint
    rw [integral_sub (hsub2.div_const (‖h‖^2)) (hYint.div_const 2),
      integral_div,integral_sub hsub hΔint,integral_sub hEint (integrable_const (1:ℝ))]
    have he := hnormal h hh
    change (∫ x, exp (Δ h x) ∂ν) = 1 at he
    rw [he,integral_const]
    simp [Measure.real, smul_eq_mul]
    unfold Y
    simp_rw [div_pow]
    rw [integral_div,integral_div,hsecond]
    ring
  have hR : (∫ x, shellResidual ℓ score truth h x ∂ν) = ∫ x, Δ h x ∂ν := by
    unfold shellResidual
    rw [integral_sub hΔint ((hprojection h).integrable (by norm_num)),hmean,sub_zero]
  rw [hR]
  rw [hQeq,abs_div,abs_of_nonneg (sq_nonneg ‖h‖)] at hqsmall
  have hbound := (div_lt_iff₀ (sq_pos_of_pos hn)).mp hqsmall
  rw [show -(∫ x, Δ h x ∂ν)-⟪J h,h⟫/2 =
    -((∫ x, Δ h x ∂ν)+⟪J h,h⟫/2) by ring,abs_neg] at hbound
  exact hbound.le



/-- Assemble the dimension-independent shell witness from a normalized
C1 model and its score moments. The dimension restriction occurs only
when the empirical shell theorem is invoked. -/
theorem normalized_shell_witness (k : ℕ) (hk : k = 2 ∨ k = 4 ∨ k = 6)
    (p : InteriorPoint V) (ℓ : T → V → ℝ) (S : T → V → V)
    (I : Matrix (Fin d) (Fin d) ℝ) (hmom : ScoreMoments ν (fun x ↦ S x p.truth) I)
    (hscoreLp : MemLp (fun x ↦ S x p.truth) 2 ν)
    {ρ : ℝ} (hρ : 0 < ρ) (hball : Metric.closedBall p.truth ρ ⊆ p.domain)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hm : ∀ q, Measurable (fun x ↦ S x q))
    (hder : ∀ x q, q ∈ Metric.closedBall p.truth ρ →
      HasFDerivAt (ℓ x) (innerSL ℝ (S x q)) q)
    (hc : ∀ x, ContinuousOn (S x) (Metric.closedBall p.truth ρ))
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBLp : MemLp B k ν)
    (henv : ∀ x q, q ∈ Metric.closedBall p.truth ρ → ‖S x q‖ ≤ B x)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, ‖h‖ ≤ ρ → ∀ x : T,
      ((1+exp (ℓ x (p.truth+h)-ℓ x p.truth))/2)*(B x)^2+(B x)^2/2 ≤ D x)
    (hnormal : ∀ h : V, ‖h‖ ≤ ρ → (∫ x, exp (ℓ x (p.truth+h)-ℓ x p.truth) ∂ν) = 1) :
    ∃ J : V ≃L[ℝ] V, (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) I ∧
      Nonempty (ShellLocalLikelihood k ν p ℓ (fun x ↦ S x p.truth) J) := by
  let op := Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp hmom.posDef.isUnit
  have hmid (x : V) : op I (op I⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : V) : op I⁻¹ (op I x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹) hleft hmid
  obtain ⟨L,hbound,hvanish,hfields⟩ := shell_fields_of_score (ν := ν) (θ := p.truth) k hk hρ ℓ S
    hℓ hm (fun x q hq ↦ (hder x q hq).hasFDerivWithinAt) hc B hBLp henv
  refine ⟨J,rfl,⟨⟨⟨ρ,hρ,hball,hmom.measurable_score,hscoreLp,hmom.centered,?_,?_,?_⟩,
    L,hbound,hvanish,
    fun r hr hrρ ↦ (hfields r hr hrρ).1,fun r hr hrρ ↦ (hfields r hr hrρ).2.1,
    fun r hr hrρ ↦ (hfields r hr hrρ).2.2.1,fun r hr hrρ ↦ (hfields r hr hrρ).2.2.2,hk⟩⟩⟩
  · apply normalized_mean_expansion p.truth ℓ S (op I) hρ hℓ hder
      hmom.measurable_score B D hB (hBLp.integrable (by exact_mod_cast (show 1 ≤ k by omega)))
      henv hDint hD hnormal
      hmom.square_integrable hmom.centered
    intro h
    have hv := hmom.variance h
    rw [variance_eq_sub (hmom.square_integrable h),hmom.centered h,
      zero_pow (by decide : 2 ≠ 0),sub_zero] at hv
    exact hv
  · intro x y
    exact (information_inner_comm hmom.posDef.isHermitian x y).trans (real_inner_comm _ _)
  · intro x hx
    have hne : x.ofLp ≠ 0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    have hh := hmom.posDef.dotProduct_mulVec_pos hne
    change 0 < ⟪op I x,x⟫
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hh

end Asymptotics.Chaining
end
