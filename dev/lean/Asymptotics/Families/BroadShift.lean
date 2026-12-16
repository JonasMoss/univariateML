module

public import Asymptotics.Families.BroadMean
public import Asymptotics.Families.BroadContinuous
public import Asymptotics.Local.UniformSum

set_option linter.style.header false

/-! # Local uniform expansion under movement of the join

For a half-line truth the first-order shift coefficient is the density
at the join. The scale and shape may move simultaneously. One event
controls every local displacement in either direction, including zero.

## Deviations

This is the spatial term in the broad log likelihood. The cost of the
thin side and the change of the unshifted log likelihood are separate.
-/

@[expose] public section

open MeasureTheory Filter Set Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {φ g : ℝ → ℝ → ℝ} {v c : ℝ} {L : ℝ → ℝ}

theorem sample_pos (s : IIDSample P (halfLaw L c)) :
    ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
  refine ae_all_iff.mpr fun i ↦ ae_of_ae_map (s.law i).aemeasurable ?_
  rw [(s.law i).map_eq]
  exact halfLaw_pos L c

noncomputable def shiftGain (φ : ℝ → ℝ) (x d b : ℝ) :=
  φ (x / b) - φ (max (x - d) 0 / b)

theorem shift_eq (φ g : ℝ → ℝ → ℝ) {x b : ℝ} (hx : 0 < x) (hb : 0 < b) (d u : ℝ) :
    shiftGain (φ u) x d b = d * quotient φ g x (d, b, u) := by
  by_cases hd : d = 0
  · simp [hd, shiftGain, max_eq_left hx.le]
  simp only [shiftGain, quotient, ite_eq_left hx, secant, ite_eq_right (div_ne_zero hd hb.ne')]
  rw [← max_div_div_right hb.le, zero_div, sub_div]
  field_simp

def ShiftExpansion (s : IIDSample P ν) (φ : ℝ → ℝ → ℝ) (v c : ℝ) : Prop :=
  ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ d b u : ℝ,
    |d| < δ → |b - 1| < δ → |u - v| < δ →
    |(∑ i : Fin n, shiftGain (φ u) (s.obs i ω) d b) - n * d * c| ≤ ε * n * |d|

theorem shift_expansion (s : IIDSample P (halfLaw L c))
    (hv : 0 < v) (h : SmoothLoss φ g)
    (henv : ∃ H : ℝ → ℝ, Integrable H (halfLaw L c) ∧
      ∀ x, ∀ p ∈ box v, |quotient φ g x p| ≤ H x)
    (hm : (∫ x, g v x ∂halfLaw L c) = c) : ShiftExpansion s φ v c := by
  have hk : IsCompact (box v) := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have h0 : box v ∈ 𝓝 (0, 1, v) :=
    prod_mem_nhds (Icc_mem_nhds (by norm_num) (by norm_num))
      (prod_mem_nhds (Icc_mem_nhds (by norm_num) (by norm_num))
        (Icc_mem_nhds (by linarith) (by linarith)))
  have he : (∫ x, quotient φ g x (0, 1, v) ∂halfLaw L c) = c := by
    refine Eq.trans (integral_congr_ae ?_) hm
    filter_upwards [halfLaw_pos L c] with x hx
    simp [quotient, secant, hx]
  obtain ⟨H, hi, hb⟩ := henv
  have hu := s.local_sum hk h0 (quotient_cont h hv) (quotient_meas h hv) hi hb he
  filter_upwards [hu, sample_pos s] with ω hw hx
  intro ε hε
  obtain ⟨δ, hδ, hd⟩ := hw ε hε
  refine ⟨min δ 1, lt_min hδ one_pos, ?_⟩
  filter_upwards [hd] with n hn d b u hd' hb' hu'
  have hbp : 0 < b := by linarith [(abs_lt.mp (lt_min_iff.mp hb').2).1]
  have hp : dist (d, b, u) (0, 1, v) < δ := by
    simp only [Prod.dist_eq, Real.dist_eq, sub_zero, max_lt_iff]
    exact ⟨(lt_min_iff.mp hd').1, (lt_min_iff.mp hb').1, (lt_min_iff.mp hu').1⟩
  simp_rw [shift_eq φ g (hx _) hbp d u]
  rw [← Finset.mul_sum, show (n : ℝ) * d * c = d * (n * c) by ring,
    ← mul_sub, abs_mul, mul_comm (ε * n)]
  exact mul_le_mul_of_nonneg_left (hn _ hp) (abs_nonneg _)

end Asymptotics.ThinEdge
