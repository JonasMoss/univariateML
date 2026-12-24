module

public import Asymptotics.Intrinsic.FirstChart
import all Asymptotics.Intrinsic.Tangent

set_option linter.style.header false

/-! # Centering is automatic for reachable root directions

## Deviations
The frame must represent the score on all directions. Reach is two-sided.
The observation carrier may vary. No chart or differentiability is used.
-/
@[expose] public section
open MeasureTheory RealInnerProductSpace Filter Topology Set Real
namespace Asymptotics.Intrinsic
variable {X : Type*} [MeasurableSpace X] {μ ν : Measure X} {p : X → ℝ}
    {Q : Set (X → ℝ)} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "L" => Lp ℝ 2 μ

/-- Reachability of both signs forces the score frame to lie in the
tangent hyperplane of the unit sphere of square roots. -/
theorem centered_of_reach (s : X → V) (J : V →ₗᵢ[ℝ] L)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hp : p ∈ Q)
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hj : ∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x)*⟪s x,v⟫)
    (hr : ∀ v : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J v‖ < δ) (v : V) :
    (∫ x, ⟪s x,v⟫ ∂ν) = 0 := by
  obtain ⟨hm,hi,hn,h1⟩ := hq p hp
  let r := (root_mem hi hn).toLp (fun x ↦ √(p x))
  have hre : ⇑r =ᵐ[μ] fun x ↦ √(p x) := (root_mem hi hn).coeFn_toLp
  have hhalf (q) (ht : q ∈ Q) : ⟪chord μ p q,r⟫ ≤ 0 := by
    obtain ⟨_,hqi,hqn,hq1⟩ := hq q ht
    rw [L2.inner_def]
    have hh := integral_mono_ae (L2.integrable_inner (𝕜 := ℝ) (chord μ p q) r)
      (hqi.sub hi) (by
        filter_upwards [hre, chord_ae hi hn hqi hqn] with x hx he
        rw [Real.inner_apply, hx, he, Pi.sub_apply]
        nlinarith only [sq_nonneg (√(q x)-√(p x)), sq_sqrt (hn x), sq_sqrt (hqn x)])
    simpa only [Pi.sub_apply, integral_sub hqi hi, hq1, h1, sub_self] using hh
  have hle (u : V) : ⟪J u,r⟫ ≤ 0 := by
    have hc : IsClosed {z : L | ⟪z,r⟫ ≤ 0} :=
      isClosed_le (continuous_id.inner continuous_const) continuous_const
    apply hc.closure_subset
    rw [Metric.mem_closure_iff]
    intro δ hδ
    obtain ⟨n,q,hq',hd⟩ := (hr u δ hδ).exists
    refine ⟨scaled μ p n q, ?_, ?_⟩
    · change ⟪√(n:ℝ) • chord μ p q,r⟫ ≤ 0
      rw [real_inner_smul_left]
      exact mul_nonpos_of_nonneg_of_nonpos (sqrt_nonneg _) (hhalf q hq')
    · rw [dist_comm, dist_eq_norm]
      exact hd
  have hz : ⟪J v,r⟫ = 0 := le_antisymm (hle v) (by simpa using hle (-v))
  rw [hl,integral_withDensity_eq_integral_toReal_smul hm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top), ← hz, L2.inner_def]
  apply integral_congr_ae
  filter_upwards [hre,hj v] with x hx he
  rw [Real.inner_apply, hx, he, ENNReal.toReal_ofReal (hn x), smul_eq_mul, mul_right_comm,
      ← sq, sq_sqrt (hn x)]

/-- Discharge the centering input of FirstChart.gaussian directly from
the chart and its frame. No trial score or common support is needed. -/
theorem FirstChart.centered {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [FiniteDimensional ℝ E] {f : E → X → ℝ} {s : X → V}
    {D : X → E →L[ℝ] ℝ} (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L)
    (H : FirstChart μ p Q f (J.toContinuousLinearMap.comp B.toContinuousLinearMap) D)
    (hj : ∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x)*⟪s x,v⟫)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1) :
    ∀ v : V, (∫ x, ⟪s x,v⟫ ∂ν) = 0 := by
  apply centered_of_reach s J hl H.truth hq hj
  intro u δ hδ
  simpa only [ContinuousLinearMap.comp_apply, ContinuousLinearEquiv.coe_coe,
    B.apply_symm_apply, LinearIsometry.coe_toContinuousLinearMap] using
    H.reach (fun q h ↦ ⟨(hq q h).2.1, (hq q h).2.2.1⟩) (B.symm u) δ hδ

end Asymptotics.Intrinsic
