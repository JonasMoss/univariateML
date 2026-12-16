module

public import Asymptotics.Families.GEVLocationContact
public import Asymptotics.Families.GEVUnitGain
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Two endpoint shifts for a held GEV location

First move the fitted exponent from contact to positive clearance.
Then compare the two exponents on the same path from contact to truth.
The second comparison cancels the common scale contribution.

## Deviations

Both endpoint paths stay near the true endpoint. Only positive clearance
uses the log shift. The contact fit is evaluated separately.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitLocation

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a b d e m u : ℝ}

variable {ε η : ℝ}

noncomputable def objective (D : Fin n → ℝ) (a u b : ℝ) := ∑ i, term a (D i) u b

noncomputable def gain (D : Fin n → ℝ) (a m u b : ℝ) :=
  2 * (objective D a u b - objective D a (-m) 1)

theorem gain_identity (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b)
    (hm : 0 < m) (hmin : ∀ i, m ≤ D i) (hh : 0 < m + u) (hu : |u| < η)
    (hm' : m < η) (hη : η ≤ a) (hε : ε ≤ 1 / 2)
    (hD : ∀ x : ℝ, |x| < η → (∀ i, 0 ≤ D i + x) →
      |drift D a x b - 1| ≤ ε/2 ∧ |drift D a x 1 - 1| ≤ ε/2 ∧
        drift D a x b ≤ b * drift D a x 1) :
    ∃ q k : ℝ, 1/2 ≤ q ∧ q ≤ 2 ∧ -k ≤ (b-1)*2 ∧ k ≤ ε ∧
      gain D a m u b = 2 * (objective D a 0 b - objective D a 0 1) +
        2 * (sqrt n * (b-1)) * logShift D m (m+u) -
        2 * (n / a) * (q * (m+u) + k*m) := by
  have hh' : -m < u := by linarith
  have h₀ : -m < 0 := neg_neg_of_pos hm
  have hx {x : ℝ} (h : -m ≤ x) : 0 < a + x := by linarith
  have hs {x : ℝ} (h : -m ≤ x) (i) : 0 ≤ D i + x := by linarith [hmin i]
  obtain ⟨v,hv,hv'⟩ := exists_hasDerivAt_eq_slope
    (f := fun x ↦ regular D a x b) (f' := fun x ↦ n / a * drift D a x b) hh'
    (fun x h ↦ (regular_deriv D hn ha (hx h.1) hb).continuousAt.continuousWithinAt)
    (fun x h ↦ regular_deriv D hn ha (hx h.1.le) hb)
  have hd {x : ℝ} (h : -m ≤ x) :=
    (regular_deriv D hn ha (hx h) (b := 1) le_rfl).sub (regular_deriv D hn ha (hx h) hb)
  obtain ⟨w,hw,hw'⟩ := exists_hasDerivAt_eq_slope
    (f := fun x ↦ regular D a x 1 - regular D a x b)
    (f' := fun x ↦ n / a * drift D a x 1 - n / a * drift D a x b) h₀
    (fun x h ↦ (hd h.1).continuousAt.continuousWithinAt) (fun x h ↦ hd h.1.le)
  have hq := abs_le.mp (hD v (abs_lt.mpr ⟨by linarith [hv.1],
    hv.2.trans (abs_lt.mp hu).2⟩) (hs hv.1.le)).1
  obtain ⟨hw1,hw2,hw3⟩ := hD w (abs_lt.mpr ⟨by linarith [hw.1],
    hw.2.trans (hm.trans hm')⟩) (hs hw.1.le)
  have hw4 : drift D a w 1 ≤ 2 := by linarith [(abs_le.mp hw2).2]
  refine ⟨drift D a v b, drift D a w 1 - drift D a w b, by linarith [hq.1],
    by linarith [hq.2], ?_, ?_, ?_⟩
  · linarith only [hw3,mul_le_mul_of_nonneg_left hw4 (sub_nonneg.mpr hb)]
  · linarith only [(abs_le.mp hw1).1,(abs_le.mp hw2).2]
  have hv'' := (eq_div_iff (sub_pos.mpr hh').ne').mp hv'
  have hw'' := (eq_div_iff (sub_pos.mpr h₀).ne').mp hw'
  have hN : 0 < sqrt (n : ℝ) := by positivity
  have hl : sqrt n * (b-1) * logShift D m (m+u) =
      (b-1) * ((∑ i, log (D i + u)) - ∑ i, log (D i + 0)) := by
    simp only [logShift, ← add_assoc, sub_add_cancel, add_zero, Finset.sum_sub_distrib]
    field_simp
  rw [gain, mul_assoc 2 (sqrt n * (b-1)), hl]
  simp only [objective, sum_term]
  linarith only [hv'',hw'']

end Asymptotics.Endpoint.GEV.UnitLocation

end
