module

public import UnivariateML.Generic.LocationScale
public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Topology.Order.IntermediateValue
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Localization of a location–scale maximum by four score signs

A continuous, strictly increasing loss derivative makes the location score
strictly decreasing. The vertical signs give a zero at each precision in the box.
Along these zeros the negative precision score increases strictly.
Thus the two horizontal faces bracket the maximizing precision,
after which the two vertical faces bracket the maximizing location.

## Deviations
The signs must hold on the full faces. This lemma takes real inequalities
as inputs and makes no claim about how they are verified.
-/

@[expose] public section

namespace UnivariateML.LocationScale.Score

open Set Real

noncomputable section

variable {n : ℕ} (psi : ℝ → ℝ)

def loc (x : Fin n → ℝ) (c k : ℝ) := ∑ i, psi (k * (x i - c))

def spread (x : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, ((x i - c) * psi (k * (x i - c)) - k⁻¹)

variable {psi} (g : ℝ → ℝ)

def objective (x : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, (log k - g (k * (x i - c)))

theorem objective_eq (x : Fin n → ℝ) (c k : ℝ) :
    objective g x c k = logLik g x (c, k⁻¹) := by
  simp [objective, logLik, log_inv, mul_comm k]

variable {g} (hd : ∀ t, HasDerivAt g (psi t) t)

section
include hd

theorem loc_deriv (x : Fin n → ℝ) (c k : ℝ) :
    HasDerivAt (fun t ↦ objective g x t k) (k * loc psi x c k) c := by
  unfold loc objective
  rw [Finset.mul_sum]
  apply HasDerivAt.fun_sum
  intro i _
  have h := ((hd (k * (x i - c))).comp c
    (((hasDerivAt_id c).const_sub (x i)).const_mul k)).const_sub (log k)
  simpa [Function.comp_def, mul_comm] using h

theorem precision_deriv (x : Fin n → ℝ) (c : ℝ) {k : ℝ} (hk : 0 < k) :
    HasDerivAt (objective g x c) (-spread psi x c k) k := by
  unfold spread objective
  rw [← Finset.sum_neg_distrib]
  apply HasDerivAt.fun_sum
  intro i _
  have h := (hasDerivAt_log hk.ne').sub ((hd (k * (x i - c))).comp k
    ((hasDerivAt_id k).mul_const (x i - c)))
  simpa [Function.comp_def, mul_comm, Pi.sub_def] using h

/-- At a global maximizer in public coordinates both precision scores vanish. -/
theorem scores {x : Fin n → ℝ} {p : ℝ × ℝ}
    (hp : p ∈ domain ∧ IsMaxOn (logLik g x) domain p) :
    loc psi x p.1 p.2⁻¹ = 0 ∧ spread psi x p.1 p.2⁻¹ = 0 := by
  have hk : 0 < p.2⁻¹ := inv_pos.mpr hp.1.2
  have hc : IsMaxOn (fun t ↦ objective g x t p.2⁻¹) univ p.1 := by
    intro t _
    simp only [objective_eq, inv_inv, Prod.mk.eta]
    exact hp.2 (show (t, p.2) ∈ domain from ⟨mem_univ _, hp.1.2⟩)
  have hs : IsMaxOn (objective g x p.1) (Ioi 0) p.2⁻¹ := by
    intro t ht
    simp only [objective_eq, inv_inv, Prod.mk.eta]
    exact hp.2 (show (p.1, t⁻¹) ∈ domain from ⟨mem_univ _, inv_pos.mpr ht⟩)
  have h₁ := (hc.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero (loc_deriv hd x _ _)
  have h₂ := (hs.isLocalMax (Ioi_mem_nhds hk)).hasDerivAt_eq_zero (precision_deriv hd x _ hk)
  exact ⟨(mul_eq_zero.mp h₁).resolve_left hk.ne', neg_eq_zero.mp h₂⟩

end

variable (hm : StrictMono psi) (hcont : Continuous psi)
variable {x : Fin n → ℝ} {a b c d : ℝ}

include hm in
private theorem loc_strict (hn : 0 < n) (hk : 0 < a) :
    StrictAnti (fun t ↦ loc psi x t a) := by
  intro l u h
  exact Finset.sum_lt_sum_of_nonempty ⟨⟨0, hn⟩, Finset.mem_univ _⟩
    fun _ _ ↦ hm (mul_lt_mul_of_pos_left (sub_lt_sub_left h _) hk)

include hcont in
private theorem loc_zero (hcd : c ≤ d) (hl : 0 ≤ loc psi x c a) (hu : loc psi x d a ≤ 0) :
    ∃ t ∈ Icc c d, loc psi x t a = 0 := by
  have hc : Continuous (fun t ↦ loc psi x t a) := by
    unfold loc
    exact continuous_finsetSum _ fun i _ ↦
      hcont.comp (continuous_const.mul (continuous_const.sub continuous_id))
  exact intermediate_value_Icc' hcd hc.continuousOn ⟨hu, hl⟩

include hm

private theorem psi_prod (u v : ℝ) : 0 ≤ (u - v) * (psi u - psi v) := by
  rcases le_total u v with h | h
  · exact mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr h)
      (sub_nonpos.mpr (hm.monotone h))
  · exact mul_nonneg (sub_nonneg.mpr h) (sub_nonneg.mpr (hm.monotone h))

/-- Summing the product of the differences cancels both location scores.
The reciprocal term gives strictness even on constant data. -/
private theorem spread_lt (hn : 0 < n) (ha : 0 < a) (hab : a < b)
    (hc : loc psi x c a = 0) (hd : loc psi x d b = 0) :
    spread psi x c a < spread psi x d b := by
  let f (t k : ℝ) (i : Fin n) := psi (k * (x i - t))
  let g (t k : ℝ) (i : Fin n) := (x i - t) * f t k i - k⁻¹
  have pos (i : Fin n) : 0 < (b - a) * (g d b i - g c a i) +
      ((c - d) * a) * f d b i - ((c - d) * b) * f c a i := by
    have hs := psi_prod hm (b * (x i - d)) (a * (x i - c))
    have hi := mul_pos (sub_pos.mpr hab) (sub_pos.mpr (inv_lt_inv₀ (ha.trans hab) ha |>.mpr hab))
    unfold g f
    convert add_pos_of_nonneg_of_pos hs hi using 1
    ring
  have H := Finset.sum_pos (s := Finset.univ) (fun i _ ↦ pos i)
    (show (Finset.univ : Finset (Fin n)).Nonempty from ⟨⟨0, hn⟩, Finset.mem_univ _⟩)
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum,
    ← Finset.mul_sum, Finset.sum_sub_distrib] at H
  change 0 < (b - a) * (spread psi x d b - spread psi x c a) +
    (c - d) * a * loc psi x d b - (c - d) * b * loc psi x c a at H
  rw [hd, hc, mul_zero, mul_zero, add_zero, sub_zero] at H
  exact sub_pos.mp (pos_of_mul_pos_right H (sub_pos.mpr hab).le)

include hd hcont in
/-- Weak signs on opposite rectangle faces localize both coordinates
of the global maximizer. A zero-width location interval is allowed. -/
theorem bracket {l u : ℝ} (hne : LocationScale.Nonconstant x) (hc : l ≤ u)
    (ha : 0 < a) (hk : a ≤ b)
    (hl : ∀ k ∈ Icc a b, 0 ≤ loc psi x l k) (hu : ∀ k ∈ Icc a b, loc psi x u k ≤ 0)
    (hlo : ∀ c ∈ Icc l u, spread psi x c a ≤ 0) (hhi : ∀ c ∈ Icc l u, 0 ≤ spread psi x c b)
    {p : ℝ × ℝ} (hp : p ∈ LocationScale.domain ∧
      IsMaxOn (LocationScale.logLik g x) LocationScale.domain p) :
    p.1 ∈ Icc l u ∧ p.2⁻¹ ∈ Icc a b := by
  obtain ⟨i, _, _⟩ := hne
  have hn : 0 < n := Nat.zero_le i.val |>.trans_lt i.isLt
  have hpos : 0 < p.2⁻¹ := inv_pos.mpr hp.1.2
  obtain ⟨hc0, hs0⟩ := scores hd hp
  have ha' := left_mem_Icc.mpr hk
  have hb' := right_mem_Icc.mpr hk
  have hprec : p.2⁻¹ ∈ Icc a b := by
    constructor
    · obtain ⟨t, ht, hz⟩ := loc_zero hcont hc (hl a ha') (hu a ha')
      exact le_of_not_gt fun h ↦ (spread_lt hm hn hpos h hc0 hz).not_ge
        ((hlo t ht).trans hs0.ge)
    · obtain ⟨t, ht, hz⟩ := loc_zero hcont hc (hl b hb') (hu b hb')
      exact le_of_not_gt fun h ↦ (spread_lt hm hn (ha.trans_le hk) h hz hc0).not_ge
        (hs0.le.trans (hhi t ht))
  have hanti := loc_strict (x := x) hm hn hpos
  exact ⟨⟨le_of_not_gt fun h ↦ (hanti h).not_ge (hc0.le.trans (hl _ hprec)),
    le_of_not_gt fun h ↦ (hanti h).not_ge ((hu _ hprec).trans hc0.ge)⟩, hprec⟩

end

end UnivariateML.LocationScale.Score
