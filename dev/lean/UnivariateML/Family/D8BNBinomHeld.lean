module

public import UnivariateML.Family.D7BNBinom
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
## Deviations

A strict witness confines every maximum in either held-shape chart.
Finiteness of all relevant stationary heights needs analytic control of
the actual profile. The weak-sign and equidispersed asymptotic branches
are separate.
-/

@[expose] public section

open Set Filter Real
open scoped Topology BigOperators

namespace UnivariateML.D8BNBinomHeld

open Base8bBNBinom

/-- A strict witness above the optimized fixed-shape NB face yields
attainment and confines all global maximizers in both symmetric charts
to a single closed box within the positive quadrant. -/
theorem held_shape_strict_witness {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2 b
    let R := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) b q.2 q.1
    let F := ∏ i, faceMass (x i) b (NegBinomial.prob x b)
    ∀ w ∈ D, F < L w →
      ∃ δ > 0, ∃ M : ℝ,
      let C := Icc δ M ×ˢ Icc δ M
      (∃ q ∈ C, IsMaxOn L D q ∧ IsMaxOn R D q) ∧
      ∀ q ∈ D, (IsMaxOn L D q ↔ q ∈ C ∧ IsMaxOn L C q) ∧
        (IsMaxOn R D q ↔ q ∈ C ∧ IsMaxOn R C q) := by
  classical
  intro D L R F w hw hf
  obtain ⟨p,hp,hm⟩ := (held_beta_face_comparison hn x hx hb).mpr ⟨w,hw,hf.le⟩
  have eq : R = L := by
    funext q
    apply Finset.prod_congr rfl
    intro i _
    simp only [gammaMass,add_right_comm q.2 b q.1,
      mul_comm (Gamma (q.2+b)),mul_comm (a := b+_)]
  have confine : ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q →
      q ∈ Icc (((K : ℝ)+1)⁻¹) ((K : ℝ)+1) ×ˢ Icc (((K : ℝ)+1)⁻¹) ((K : ℝ)+1) := by
    by_contra! h
    choose q hq hqm he using h
    have hEsc (δ M : ℝ) (hδ : 0 < δ) :
        ∀ᶠ j in atTop, ¬ ((q j).2 ∈ Icc δ M ∧ (q j).1 ∈ Icc δ M) := by
      have hu : Tendsto (fun j : ℕ ↦ (j : ℝ)+1) atTop atTop :=
        tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop
      have hv : Tendsto (fun j : ℕ ↦ ((j : ℝ)+1)⁻¹) atTop (𝓝 0) :=
        tendsto_inv_atTop_zero.comp hu
      filter_upwards [hu.eventually_ge_atTop M,hv.eventually (gt_mem_nhds hδ)] with j hj hj'
      rintro ⟨ha,hr⟩
      exact he j ⟨⟨hj'.le.trans hr.1,hr.2.trans hj⟩,⟨hj'.le.trans ha.1,ha.2.trans hj⟩⟩
    have hLim : Tendsto (fun j ↦ L (q j)) atTop (𝓝 (L p)) := by
      exact tendsto_const_nhds.congr (fun j ↦ le_antisymm (hqm j hp) (hm (hq j)))
    have hOpt (r : ℝ) (hr : 0 < r) (a : ℝ) (ha : 0 < a) :
        (∏ i, gammaMass (x i) r a b) ≤ L p := hm (a := (r,a)) ⟨hr,ha⟩
    have H := (held_beta_positive_maximizing_escape hn x hx hb
      (fun j ↦ ⟨(hq j).2,(hq j).1⟩) hEsc hOpt hLim).1
    exact hf.not_ge ((hm hw).trans_eq H)
  obtain ⟨K,hK⟩ := confine
  let δ := ((K : ℝ)+1)⁻¹
  let M := (K : ℝ)+1
  let C := Icc δ M ×ˢ Icc δ M
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hC : C ⊆ D := fun _ ⟨h₁,h₂⟩ ↦ ⟨hδ.trans_le h₁.1,hδ.trans_le h₂.1⟩
  have hpC : p ∈ C := hK p hp hm
  refine ⟨δ,hδ,M,⟨p,hpC,hm,eq.symm ▸ hm⟩,?_⟩
  intro q hq
  have H : IsMaxOn L D q ↔ q ∈ C ∧ IsMaxOn L C q := by
    refine ⟨fun hh ↦ ⟨hK q hq hh,hh.of_subset hC⟩,?_⟩
    rintro ⟨_,hh⟩ r hr
    exact (hm hr).trans (hh hpC)
  exact ⟨H,eq.symm ▸ H⟩

end UnivariateML.D8BNBinomHeld
end
