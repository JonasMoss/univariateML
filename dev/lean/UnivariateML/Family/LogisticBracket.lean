module

public import UnivariateML.Family.LogisticRoot
import Mathlib.Topology.Order.IntermediateValue
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Localization of a logistic maximum by four score signs

The location score has a unique zero for a fixed positive precision.
Along these zeros the negative precision score increases strictly.
Thus the two horizontal faces bracket the maximizing precision,
after which the two vertical faces bracket the maximizing location.

## Deviations
The signs must hold on the full faces. This lemma takes real inequalities
as inputs and makes no claim about how they are verified.
-/

@[expose] public section

open Set

namespace UnivariateML.Logistic

variable {n : ℕ} {x : Fin n → ℝ} {a b c d : ℝ}

private theorem loc_strict (hn : 0 < n) (hk : 0 < a) :
    StrictAnti (fun t ↦ loc x t a) := by
  intro l u h
  exact Finset.sum_lt_sum_of_nonempty ⟨⟨0, hn⟩, Finset.mem_univ _⟩
    fun _ _ ↦ psi_strict (mul_lt_mul_of_pos_left (sub_lt_sub_left h _) hk)

private theorem loc_zero (hcd : c ≤ d) (hl : 0 ≤ loc x c a) (hu : loc x d a ≤ 0) :
    ∃ t ∈ Icc c d, loc x t a = 0 := by
  have hc : Continuous (fun t ↦ loc x t a) := by
    unfold loc
    exact continuous_finsetSum _ fun i _ ↦
      psi_continuous.comp (continuous_const.mul (continuous_const.sub continuous_id))
  exact intermediate_value_Icc' hcd hc.continuousOn ⟨hu, hl⟩

private theorem psi_prod (u v : ℝ) : 0 ≤ (u - v) * (psi u - psi v) := by
  rcases le_total u v with h | h
  · exact mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr h)
      (sub_nonpos.mpr (psi_strict.monotone h))
  · exact mul_nonneg (sub_nonneg.mpr h) (sub_nonneg.mpr (psi_strict.monotone h))

/-- Summing the product of the differences cancels both location scores.
The reciprocal term gives strictness even on constant data. -/
private theorem spread_lt (hn : 0 < n) (ha : 0 < a) (hab : a < b)
    (hc : loc x c a = 0) (hd : loc x d b = 0) :
    spread x c a < spread x d b := by
  let f (t k : ℝ) (i : Fin n) := psi (k * (x i - t))
  let g (t k : ℝ) (i : Fin n) := (x i - t) * f t k i - k⁻¹
  have pos (i : Fin n) : 0 < (b - a) * (g d b i - g c a i) +
      ((c - d) * a) * f d b i - ((c - d) * b) * f c a i := by
    have hs := psi_prod (b * (x i - d)) (a * (x i - c))
    have hi := mul_pos (sub_pos.mpr hab) (sub_pos.mpr (inv_lt_inv₀ (ha.trans hab) ha |>.mpr hab))
    unfold g f
    convert add_pos_of_nonneg_of_pos hs hi using 1
    ring
  have H := Finset.sum_pos (s := Finset.univ) (fun i _ ↦ pos i)
    (show (Finset.univ : Finset (Fin n)).Nonempty from ⟨⟨0, hn⟩, Finset.mem_univ _⟩)
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum,
    ← Finset.mul_sum, Finset.sum_sub_distrib] at H
  change 0 < (b - a) * (spread x d b - spread x c a) +
    (c - d) * a * loc x d b - (c - d) * b * loc x c a at H
  rw [hd, hc, mul_zero, mul_zero, add_zero, sub_zero] at H
  exact sub_pos.mp (pos_of_mul_pos_right H (sub_pos.mpr hab).le)

/-- Weak signs on opposite rectangle faces localize both coordinates
of the global maximizer. A zero-width location interval is allowed. -/
theorem bracket {l u : ℝ} (hne : LocationScale.Nonconstant x) (hc : l ≤ u)
    (ha : 0 < a) (hk : a ≤ b)
    (hl : ∀ k ∈ Icc a b, 0 ≤ loc x l k) (hu : ∀ k ∈ Icc a b, loc x u k ≤ 0)
    (hlo : ∀ c ∈ Icc l u, spread x c a ≤ 0) (hhi : ∀ c ∈ Icc l u, 0 ≤ spread x c b)
    {p : ℝ × ℝ} (hp : p ∈ LocationScale.domain ∧
      IsMaxOn (LocationScale.logLik LocScaleInstances.logisticLoss x) LocationScale.domain p) :
    p.1 ∈ Icc l u ∧ p.2⁻¹ ∈ Icc a b := by
  obtain ⟨i, _, _⟩ := hne
  have hn : 0 < n := Nat.zero_le i.val |>.trans_lt i.isLt
  have hpos : 0 < p.2⁻¹ := inv_pos.mpr hp.1.2
  obtain ⟨hc0, hs0⟩ := scores hp
  have ha' := left_mem_Icc.mpr hk
  have hb' := right_mem_Icc.mpr hk
  have hprec : p.2⁻¹ ∈ Icc a b := by
    constructor
    · obtain ⟨t, ht, hz⟩ := loc_zero hc (hl a ha') (hu a ha')
      exact le_of_not_gt fun h ↦ (spread_lt hn hpos h hc0 hz).not_ge
        ((hlo t ht).trans hs0.ge)
    · obtain ⟨t, ht, hz⟩ := loc_zero hc (hl b hb') (hu b hb')
      exact le_of_not_gt fun h ↦ (spread_lt hn (ha.trans_le hk) h hz hc0).not_ge
        (hs0.le.trans (hhi t ht))
  have hanti := loc_strict (x := x) hn hpos
  exact ⟨⟨le_of_not_gt fun h ↦ (hanti h).not_ge (hc0.le.trans (hl _ hprec)),
    le_of_not_gt fun h ↦ (hanti h).not_ge ((hu _ hprec).trans hc0.ge)⟩, hprec⟩

end UnivariateML.Logistic
