module

public import Asymptotics.Families.FKMLMixedGainBase
public import Asymptotics.Families.FKMLMultiBound
import Asymptotics.Families.FKMLMultiSum
import Asymptotics.Families.FKMLMultiPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing FKML likelihoods at the same displaced endpoint

Use the relative likelihood bound in both directions at identical gap
displacement. The pivot coefficient and the relative endpoint loss then
vanish exactly. The remaining contrast is the regular quadratic evaluated
at the actual slow coordinates, even when a hold couples these coordinates
to the endpoint shift.

## Deviations
The fast shape is in [1/2, 1) and the slow one in [-1, 1/2). The stated
relative clearance is required, as is positivity of the fitted densities.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart}
  {R ε : ℝ}

def slowCost (q : Chart) (Z : V) :=
  criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info q.2.1 q.2.2)) Z

theorem same_shift (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hR : 0 < R) (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ (m : ℝ) (x : V), |m| ≤ δ → ‖x‖ ≤ δ →
      |(n : ℝ) ^ q.2.1 * m| ≤ R → ‖√(n : ℝ) • x‖ ≤ R →
      let p := fun i ↦ s.obs i w
      let z := multiChart false q m x
      (∀ i < n, (1 + R)⁻¹ * gap q.2.1 q.2.2 (p i) ≤ gap q.2.1 q.2.2 (p i) + m) →
      z ∈ domain → (∀ i < n, 0 < density (physical q (p i)) z) →
      ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap q.2.1 q.2.2 (u i) = gap q.2.1 q.2.2 (p i) + m) ∧
      |logTotal q p n z - logTotal q p n q - logChange q.2.1 q.2.2 n p u +
        slowCost q (normalizedScore s (score q.2.1 q.2.2) n w) (√(n : ℝ) • x)| ≤
        ε * ‖√(n : ℝ) • x‖ ^ 2 + K * n * m ^ 2 := by
  have hb : MultiBound false s q := by
    apply multi_bound_closed false s hq ht hr (.inl rfl)
    exact fun j hj ↦ multi_left false hq ht hr j hj (multi_path false hq ht hr j hj)
  obtain ⟨c, _, h⟩ := hb R hR
  obtain ⟨δ, hδ, K, hK, h⟩ := h ε hε
  refine ⟨δ, hδ, K, hK, ?_⟩
  filter_upwards [sample_interior s, base_shift s hq ht hr.2 hR, h] with w hp hw hw'
  filter_upwards [hw, hw'] with n hn hcmp m x hm hx hmr hxr
  dsimp only
  intro hg hz hd
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  have hg' (i : ℕ) (hi : i < n) : 0 < gap q.2.1 q.2.2 (s.obs i w) + m := by
    have h := (rpow_pos_of_pos (hp i).1 q.2.1).trans_le
      (power_le_gap ht₀ hq.2.2 ⟨(hp i).1.le, (hp i).2⟩)
    exact (mul_pos (by positivity) h).trans_le (hg i hi)
  obtain ⟨hz₀, hd₀, u, hu, he⟩ := hn m hmr hg'
  refine ⟨u, hu, ?_⟩
  have h₀ : ‖(0 : V)‖ ≤ δ := by simpa using hδ.le
  have h₁ := hcmp m m x 0 hm hm hx h₀ hmr (by simpa using hR.le) hg (by simp) (by simp)
    hz hz₀ hd hg' u hu (by simp [pivotFactor])
  have h₂ := hcmp m m 0 x hm hm h₀ hx hmr hxr hg (by simp) (by simp)
    hz₀ hz hd₀ hg' u hu (by simp [pivotFactor])
  simp [charge, criterion, logAt] at h₁ h₂
  rw [← he, norm_smul, mul_pow, Real.norm_eq_abs, sq_abs, sq_sqrt (by positivity)]
  unfold logTotal multiChart slowCost criterion
  rw [map_smul, abs_le]
  simp only [PiLp.zero_apply]
  constructor <;> linarith only [h₁, h₂]

end Asymptotics.FKMLMixed
