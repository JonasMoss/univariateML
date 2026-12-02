module

public import Asymptotics.Equivariance.Affine
import all Asymptotics.Equivariance.Affine
public import Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Equivariance

open Endpoint

/-- Scale equivariance of the actual likelihood, including its zero branch. -/
theorem powerBeta_likelihood_scale {n : ℕ} (hn : 0 < n) {α c : ℝ}
    (hc : 0 < c) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) (b : ℝ) :
    likelihood α (fun i ↦ c*x i) (c*b) = likelihood α x b / c^n := by
  have hf : (∀ i, c*x i < c*b) ↔ ∀ i, x i < b := by
    constructor <;> intro h i
    · exact lt_of_mul_lt_mul_left (h i) hc.le
    · exact mul_lt_mul_of_pos_left (h i) hc
  unfold likelihood
  rw [if_congr hf rfl rfl]
  split_ifs with hb
  · have hb0 : 0 < b := (hx ⟨0,hn⟩).trans (hb ⟨0,hn⟩)
    have he : logLik α (fun i ↦ c*x i) (c*b) = logLik α x b - n*Real.log c := by
      unfold logLik
      have hlog (i : Fin n) : Real.log (c*b-c*x i) = Real.log c + Real.log (b-x i) := by
        rw [← mul_sub, Real.log_mul hc.ne' (sub_pos.mpr (hb i)).ne']
      simp_rw [hlog, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
        Fintype.card_fin, nsmul_eq_mul, Real.log_mul hc.ne' hb0.ne']
      ring
    rw [he, Real.exp_sub, Real.exp_nat_mul, Real.exp_log hc]
  · simp

/-- Fractional endpoint limit at arbitrary positive true endpoint b₀.
The observation law is the affine pushforward of the standardized law. -/
theorem powerBeta_mle_limit_scaled {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α b₀ : ℝ}
    (hα : 1 < α) (hα2 : α < 2) (hb₀ : 0 < b₀)
    (s : IIDSample P (affineLaw (powerBetaLaw α) 0 b₀)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ w ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i w)) univ (B.estimate n w)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n w ↦ endpointScale α n * (B.estimate n w - b₀))
      atTop (fun w ↦ b₀ * poissonRoot α w) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  let S := normalizeSample hb₀ s
  let M : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ B.estimate n w / b₀, fun n ↦ (B.measurable_estimate n).div_const _⟩
  apply endpoint_limit B.estimate (endpointScale α) hb₀ (poissonRoot α)
  apply powerBeta_mle_limit hα hα2 S M
  intro n hn
  have hp : ∀ᵐ w ∂P, ∀ i : Fin n, 0 < S.obs i w := by
    apply ae_all_iff.mpr
    intro i
    apply (S.law i).ae_iff (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  filter_upwards [hp,hB n hn] with w hw hm
  let e : ℝ ≃ ℝ :=
    ⟨fun x ↦ b₀*x, fun x ↦ x/b₀, fun x ↦ by field_simp,
      fun x ↦ by field_simp⟩
  have hx : (fun i : Fin n ↦ b₀*S.obs i w) = fun i : Fin n ↦ s.obs i w := by
    funext i
    unfold S normalizeSample normalize
    simp only [Function.comp_apply]
    field_simp
    ring
  have hM : e (M.estimate n w) = B.estimate n w := by
    change b₀*(B.estimate n w/b₀) = _
    field_simp
  apply (maxOn_equiv e (D := univ) (fun _ ↦ by simp)
    (likelihood α (fun i : Fin n ↦ S.obs i w))
    (likelihood α (fun i : Fin n ↦ s.obs i w))
    (fun y ↦ y/b₀^n) (fun _ _ h ↦ div_lt_div_of_pos_right h (pow_pos hb₀ _))
    (fun p _ ↦ by rw [← hx]; exact powerBeta_likelihood_scale hn hb₀ _ hw p)
    (mem_univ _)).mp
  rwa [hM]

end Asymptotics.Equivariance

end
