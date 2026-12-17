module

public import Asymptotics.Families.NIGNormalLLN
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform quadratic approximation of the NIG likelihood at Gaussian truth

Split the empirical error into the centered second-order coefficient
and a sum of residuals. A two-sided remainder estimate on a moving
sample window gives the local expansion. A one-sided estimate on a
fixed parameter neighborhood gives the relative upper bound.

## Deviations

Both results take the respective pointwise cubic estimates as hypotheses.
The fourth coordinate must be positive for the ordinary NIG likelihood.
-/

@[expose] public section
open Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def ll (s : IIDSample P (gaussianReal 0 1)) (n : ℕ) (ω : Ω) (u : V) :=
  ∑ i ∈ Finset.range n, (actual u (s.obs i ω) - truth (s.obs i ω))

private theorem decompose (s : IIDSample P (gaussianReal 0 1))
    {n : ℕ} (hn : 0 < n) (ω : Ω) (u : V) :
    ll s n ω u - objective (normalizedScore s score n ω) (√(n : ℝ) • u) =
      (∑ i ∈ Finset.range n, residual u (s.obs i ω)) +
      ((∑ i ∈ Finset.range n, quad u (s.obs i ω)) + (n : ℝ) * bil u u / 2) := by
  have hb : bil (√(n : ℝ) • u) (√(n : ℝ) • u) = (n : ℝ) * bil u u := by
    calc
      _ = (√(n : ℝ))^2 * bil u u := by
        simp only [bil,PiLp.smul_apply,smul_eq_mul]
        ring
      _ = _ := by rw [sq_sqrt (Nat.cast_nonneg _)]
  have hl : ⟪normalizedScore s score n ω,√(n : ℝ) • u⟫ =
      ∑ i ∈ Finset.range n, ⟪u,score (s.obs i ω)⟫ := by
    rw [normalizedScore,real_inner_comm,real_inner_smul_left,real_inner_smul_right,
      mul_inv_cancel_left₀ (by positivity : √(n : ℝ) ≠ 0),inner_sum]
  simp only [ll,objective,hb,hl,residual,Finset.sum_sub_distrib]
  ring

private theorem sum_bound {n : ℕ} {w r : ℕ → ℝ} {u : V} {C M η : ℝ}
    (hc : 0 < C) (hm : 0 < M) (hw : (∑ i ∈ Finset.range n, w i) ≤ M * n)
    (hu : ‖u‖ ≤ η / (C * M))
    (hr : ∀ i < n, r i ≤ C * ‖u‖ ^ 3 * w i) :
    (∑ i ∈ Finset.range n, r i) ≤ η * n * ‖u‖^2 := by
  calc
    _ ≤ ∑ i ∈ Finset.range n, C * ‖u‖ ^ 3 * w i :=
      Finset.sum_le_sum fun i hi ↦ hr i (Finset.mem_range.mp hi)
    _ ≤ C * ‖u‖ ^ 3 * (M * n) := by
      rw [← Finset.mul_sum]
      exact mul_le_mul_of_nonneg_left hw (by positivity)
    _ = ‖u‖ * (C * M) * n * ‖u‖^2 := by ring
    _ ≤ _ := by
      have := (le_div_iff₀ (by positivity : 0 < C * M)).mp hu
      gcongr

/-- Uniform expansion on bounded root-n windows, for positive shape. -/
theorem lan (hc : ∃ δ > 0, ∃ C > 0, ∀ u : V, ∀ x : ℝ, 0 < u 3 →
      ‖u‖ * (1 + |x|)^2 ≤ δ → |residual u x| ≤ C * ‖u‖ ^ 3 * weight x)
    (s : IIDSample P (gaussianReal 0 1)) {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ u : V, 0 < u 3 →
      ‖√(n : ℝ) • u‖ ≤ R →
      |ll s n ω u - objective (normalizedScore s score n ω) (√(n : ℝ) • u)| ≤ ε := by
  obtain ⟨δ,hδ,C,hC,hres⟩ := hc
  obtain ⟨M,hM,hw⟩ := weight_lln s
  have ht : Tendsto (fun n : ℕ ↦ R * (√(n : ℝ))⁻¹) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.const_mul R)
  filter_upwards [hw,quadratic_lln s,sample_window s hR hδ] with ω hw hq hx ε hε
  let η := ε / 2 / R^2
  have hη : 0 < η := by unfold η; positivity
  filter_upwards [hw,hq η hη,hx,eventually_gt_atTop 0,
    ht.eventually_lt_const (by positivity : 0 < η / (C * M))] with n hw hq hx hn ht u hb hu
  have hsmall : ‖u‖ ≤ R * (√(n : ℝ))⁻¹ := by
    rw [← div_eq_mul_inv,le_div_iff₀ (by positivity),mul_comm]
    simpa only [norm_smul,norm_of_nonneg (sqrt_nonneg _)] using hu
  have hr (i : ℕ) (hi : i < n) :
      |residual u (s.obs i ω)| ≤ C * ‖u‖ ^ 3 * weight (s.obs i ω) :=
    hres u _ hb ((mul_le_mul_of_nonneg_right hsmall (sq_nonneg _)).trans (hx i hi).le)
  have hsize : η * n * ‖u‖^2 ≤ ε / 2 := by
    have hv := pow_le_pow_left₀ (norm_nonneg _) hu 2
    rw [norm_smul,norm_of_nonneg (sqrt_nonneg _),mul_pow,sq_sqrt (Nat.cast_nonneg _)] at hv
    rw [mul_assoc]
    exact (mul_le_mul_of_nonneg_left hv hη.le).trans (div_mul_cancel₀ _ (by positivity)).le
  rw [decompose s hn]
  exact (abs_add_le _ _).trans ((add_le_add
    ((Finset.abs_sum_le_sum_abs _ _).trans
      ((sum_bound hC hM hw (hsmall.trans ht.le) hr).trans hsize))
    ((hq u).trans hsize)).trans (add_halves ε).le)

/-- A one-sided relative bound on a fixed neighborhood. -/
theorem upper (hg : ∃ r > 0, ∃ K > 0, ∀ u : V, ∀ x : ℝ, 0 < u 3 →
      ‖u‖ ≤ r → residual u x ≤ K * ‖u‖ ^ 3 * weight x)
    (s : IIDSample P (gaussianReal 0 1)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ u : V, 0 < u 3 → ‖u‖ ≤ δ →
      ll s n ω u - objective (normalizedScore s score n ω) (√(n : ℝ) • u) ≤
        ε * ‖√(n : ℝ) • u‖^2 := by
  obtain ⟨r,hr,K,hK,hres⟩ := hg
  obtain ⟨M,hM,hw⟩ := weight_lln s
  refine ⟨min r (ε / 2 / (K * M)),by positivity,?_⟩
  filter_upwards [hw,quadratic_lln s] with ω hw hq
  filter_upwards [hw,hq _ (half_pos hε),eventually_gt_atTop 0] with n hw hq hn u hb hu
  obtain ⟨hur,hus⟩ := le_min_iff.mp hu
  rw [decompose s hn,norm_smul,norm_of_nonneg (sqrt_nonneg _),mul_pow,
    sq_sqrt (Nat.cast_nonneg _)]
  refine (add_le_add (sum_bound hK hM hw hus (fun i _ ↦ hres u (s.obs i ω) hb hur))
    ((le_abs_self _).trans (hq u))).trans ?_
  exact le_of_eq (by ring)

end Asymptotics.NIGNormalFit
